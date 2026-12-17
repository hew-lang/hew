//! Native node endpoints. The generated entry point references just the
//! selected factories, so section GC can discard unselected drivers.
use crate::peer_binding::{PeerAuthSnapshot, TransportSelection};
use crate::transport::{self, HewTransport};
use hew_cabi::node::{ALL, QUIC, TCP, UNIX};
use std::sync::OnceLock;

type Constructor = unsafe extern "C" fn() -> *mut HewTransport;
static UNIX_DRIVER: OnceLock<Constructor> = OnceLock::new();
static TCP_DRIVER: OnceLock<Constructor> = OnceLock::new();
static QUIC_DRIVER: OnceLock<Constructor> = OnceLock::new();

/// Link the Unix node driver into this process.
#[no_mangle]
pub extern "C" fn hew_node_enable_unix() {
    UNIX_DRIVER.get_or_init(|| transport::hew_transport_unix_new);
}

/// Link the TCP node driver into this process.
#[no_mangle]
pub extern "C" fn hew_node_enable_tcp() {
    TCP_DRIVER.get_or_init(|| transport::hew_transport_tcp_new);
}

/// Link the QUIC driver when available. An unsupported build cannot admit QUIC.
#[no_mangle]
pub extern "C" fn hew_node_enable_quic() {
    #[cfg(feature = "quic")]
    QUIC_DRIVER.get_or_init(|| crate::quic_mesh::hew_transport_quic_mesh_new);
}

/// Native hosts that construct nodes directly own their own process entry.
pub(crate) fn register_all() {
    hew_node_enable_unix();
    hew_node_enable_tcp();
    hew_node_enable_quic();
}

pub(crate) const fn scheme(kind: TransportSelection) -> &'static str {
    match kind {
        TransportSelection::Unix => "unix",
        TransportSelection::Tcp => "tcp",
        TransportSelection::QuicMesh => "quic",
    }
}

pub(crate) const fn bit(kind: TransportSelection) -> u8 {
    match kind {
        TransportSelection::Unix => UNIX,
        TransportSelection::Tcp => TCP,
        TransportSelection::QuicMesh => QUIC,
    }
}

fn driver(kind: TransportSelection) -> &'static OnceLock<Constructor> {
    match kind {
        TransportSelection::Unix => &UNIX_DRIVER,
        TransportSelection::Tcp => &TCP_DRIVER,
        TransportSelection::QuicMesh => &QUIC_DRIVER,
    }
}

pub(crate) fn allowed_policy() -> Result<u8, &'static str> {
    let compiled = [
        TransportSelection::Unix,
        TransportSelection::Tcp,
        TransportSelection::QuicMesh,
    ]
    .into_iter()
    .filter(|&kind| driver(kind).get().is_some())
    .fold(0, |mask, kind| mask | bit(kind));
    let policy = crate::env::ENV_LOCK.read_access(|()| std::env::var("HEW_TRANSPORTS"));
    let mask = match policy.as_deref() {
        Err(std::env::VarError::NotPresent) => ALL,
        Ok(list) => hew_cabi::node::transports(list).ok_or("invalid HEW_TRANSPORTS value")?,
        Err(_) => return Err("HEW_TRANSPORTS is not valid UTF-8"),
    };
    Ok(compiled & mask)
}

pub(crate) fn allowed() -> u8 {
    allowed_policy().unwrap_or(0)
}

/// # Safety
/// The caller must destroy the returned transport when it is no longer used.
pub(crate) unsafe fn create(
    kind: TransportSelection,
    auth: &PeerAuthSnapshot,
) -> *mut HewTransport {
    let Some(new) = driver(kind).get() else {
        return std::ptr::null_mut();
    };
    // SAFETY: the factory returns a private transport owned by this call.
    let handle = unsafe { new() };
    #[cfg(feature = "quic")]
    if kind == TransportSelection::QuicMesh && !handle.is_null() {
        // SAFETY: the constructor publishes the driver before returning its handle.
        unsafe {
            if transport::mesh_driver().is_none_or(|ops| (ops.install)(handle, auth) != 0) {
                crate::hew_node::free_transport(handle);
                return std::ptr::null_mut();
            }
        }
    }
    #[cfg(not(feature = "quic"))]
    let _ = auth;
    handle
}

/// Parse one concrete URI. Listeners must name a numeric interface. Diallers
/// may resolve DNS, but must supply a nonzero port. Socket paths never carry
/// an authority or a remote share.
pub(crate) fn parse(uri: &str, listening: bool) -> Option<(TransportSelection, &str)> {
    if uri
        .chars()
        .any(|c| c.is_control() || matches!(c, '?' | '#' | '%'))
    {
        return None;
    }
    let (scheme, address) = uri.split_once("://")?;
    let kind = match hew_cabi::node::carrier(scheme)? {
        UNIX if !address.starts_with("//") => {
            let path = transport::unix_socket_path(uri)?.to_str()?;
            return Some((TransportSelection::Unix, path));
        }
        TCP => TransportSelection::Tcp,
        QUIC => TransportSelection::QuicMesh,
        _ => return None,
    };
    if let Ok(socket) = address.parse::<std::net::SocketAddr>() {
        return (listening || (socket.port() != 0 && !socket.ip().is_unspecified()))
            .then_some((kind, address));
    }
    let (host, port) = address.rsplit_once(':')?;
    if listening
        || !port.bytes().all(|b| b.is_ascii_digit())
        || port.parse::<u16>().ok()? == 0
        || host.len() > 253
        || host.bytes().all(|b| b.is_ascii_digit() || b == b'.')
        || !host.trim_end_matches('.').split('.').all(valid_label)
        || host.ends_with("..")
    {
        return None;
    }
    Some((kind, address))
}

fn valid_label(label: &str) -> bool {
    !label.is_empty()
        && label.len() <= 63
        && !label.starts_with('-')
        && !label.ends_with('-')
        && label
            .bytes()
            .all(|c| c.is_ascii_alphanumeric() || c == b'-')
}

/// Discovery selects a route, never a principal. Resolve once per explicit
/// dial or seed and keep the concrete endpoint with the admitted peer.
pub(crate) fn resolve(uri: &str) -> Option<String> {
    let Some(name) = uri.strip_prefix("hew://") else {
        return parse(uri, false).map(|_| uri.to_owned());
    };
    let routes = crate::env::ENV_LOCK.read_access(|()| std::env::var("HEW_ROUTES").ok())?;
    lookup(name, &routes)
}

fn lookup(name: &str, routes: &str) -> Option<String> {
    let mut target = None;
    for entry in routes.lines().filter(|line| !line.is_empty()) {
        let (key, uri) = entry.split_once('=')?;
        let key = key.strip_prefix("hew://")?;
        let (domain, service) = key.split_once('/')?;
        if !domain.split('.').all(valid_label) || !service.split('/').all(valid_label) {
            return None;
        }
        parse(uri, false)?;
        if key == name && target.replace(uri.to_owned()).is_some() {
            return None;
        }
    }
    target
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn concrete_endpoints_have_distinct_bind_and_dial_rules() {
        assert_eq!(
            parse("tcp://[::1]:443", false),
            Some((TransportSelection::Tcp, "[::1]:443"))
        );
        assert!(parse("tcp://0.0.0.0:0", true).is_some());
        assert!(parse("tcp://0.0.0.0:0", false).is_none());
        assert!(parse("quic://example.org:443", false).is_some());
        assert!(parse("tcp://example.org:443", true).is_none());
        for bad in [
            "localhost:443",
            "unix://host/path",
            "unix:////host/x",
            "unix:foo",
            "tcp://a@b:443",
            "tcp://a:23/path",
            "quic://a:0",
            "quic://a:+12",
            "tcp://1.2.3:4",
            "wss://a:443",
            "tcp://a:12?foo",
            "tcp://a:80#x",
            "tcp://a:80\0",
            "tcp://a..b:1",
        ] {
            assert!(parse(bad, false).is_none(), "{bad}");
        }
    }

    #[test]
    fn logical_names_have_one_explicit_concrete_route() {
        let routes =
            "hew://production/orders=quic://orders:443\nhew://test/orders=tcp://localhost:9000";
        assert_eq!(
            lookup("production/orders", routes).as_deref(),
            Some("quic://orders:443")
        );
        assert!(lookup("other/orders", routes).is_none());
        assert!(lookup("test/orders", &format!("{routes}\n{routes}")).is_none());
        assert!(lookup("test/orders", "hew://test/orders=hew://production/orders").is_none());
    }
}
