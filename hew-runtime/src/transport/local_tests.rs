use super::*;
use std::ffi::CString;

#[test]
fn unix_transport_exposes_the_stream_for_node_tls_and_cancels_reads() {
    let directory = tempfile::tempdir().unwrap();
    let path = directory.path().join("node.sock");
    let bind = CString::new(format!("unix:{}", path.display())).unwrap();
    let dial = CString::new(path.to_str().unwrap()).unwrap();
    // SAFETY: this test owns both transports, keeps addresses live through
    // bind and dial, and destroys each transport exactly once.
    unsafe {
        let server = hew_transport_unix_new();
        let client = hew_transport_unix_new();
        let ops = &*(*server).ops;
        assert!(hew_transport_is_unix(server));
        assert!(!hew_transport_is_tcp(server));
        assert_eq!(ops.listen.unwrap()((*server).r#impl, bind.as_ptr()), 0);
        assert_eq!(ops.listen.unwrap()((*client).r#impl, bind.as_ptr()), -1);
        let outbound = ops.connect.unwrap()((*client).r#impl, dial.as_ptr());
        assert_ne!(outbound, HEW_CONN_INVALID);
        let inbound = ops.accept.unwrap()((*server).r#impl, 2000);
        let sender = node_socket(client, outbound).unwrap();
        let receiver = node_socket(server, inbound).unwrap();
        with_connection_attempt_deadline(|| {
            assert!(sender.write_all(b"peer"));
            let mut data = [0; 4];
            assert!(receiver.read_exact(&mut data));
            assert_eq!(&data, b"peer");
            hew_transport_cancel_io(server);
            assert!(!receiver.read_exact(&mut data));
        });
        for transport in [server, client] {
            ops.destroy.unwrap()((*transport).r#impl);
            drop(Box::from_raw(transport));
        }
    }
    assert!(path.symlink_metadata().is_err());
}

#[test]
fn binding_never_replaces_an_existing_file() {
    let directory = tempfile::tempdir().unwrap();
    let path = directory.path().join("occupied");
    std::fs::write(&path, b"keep").unwrap();
    assert!(local::bind(&path).is_err());
    assert_eq!(std::fs::read(path).unwrap(), b"keep");
}

#[cfg(unix)]
#[test]
fn closing_a_replaced_listener_preserves_its_successor() {
    let directory = tempfile::tempdir().unwrap();
    let path = directory.path().join("node");
    let first = local::bind(&path).unwrap();
    std::fs::remove_file(&path).unwrap();
    let second = local::bind(&path).unwrap();
    drop(first);
    std::os::unix::net::UnixStream::connect(&path).unwrap();
    drop(second);
    assert!(!path.exists());
}

#[test]
fn unix_endpoints_require_an_absolute_local_path() {
    for invalid in [
        "unix:relative",
        "unix://other/socket",
        "unix:",
        "127.0.0.1:1234",
        "unix:/run/../socket",
    ] {
        assert!(unix_socket_path(invalid).is_none(), "{invalid}");
    }
    #[cfg(windows)]
    {
        for invalid in [
            r"\\host\share\socket",
            r"\\?\C:\socket",
            "unix:C:socket",
            "unix:///C:/sock:stream",
        ] {
            assert!(unix_socket_path(invalid).is_none(), "{invalid}");
        }
        assert_eq!(
            unix_socket_path("unix:///C:/hew/socket"),
            Some(std::path::Path::new("C:/hew/socket"))
        );
    }
}
