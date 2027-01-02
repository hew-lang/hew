//! Connection producers own the address, DNS work and any undelivered socket.

use std::ffi::c_void;
use std::net::{TcpStream, ToSocketAddrs};
use std::sync::Arc;
use std::time::Duration;

use hew_cabi::string::{string_as_str, HewString};

use super::{HewAsyncIo, IoFailure, IoProducer, IoValue};
use crate::blocking_pool::{shared_blocking_pool_opt, submit_waiting_owned, HewBlockingPool};
use crate::wake::HewWaker;

struct ConnectJob {
    address: String,
    operation: IoProducer,
}

impl ConnectJob {
    fn run(&self) -> Result<IoValue, IoFailure> {
        let addresses =
            crate::generator::host("use the network", || self.address.to_socket_addrs())
                .map_err(|error| IoFailure::from_io("resolve TCP address", &error))?;
        let mut last_error = std::io::Error::new(
            std::io::ErrorKind::AddrNotAvailable,
            "no addresses resolved",
        );
        for address in addresses {
            if !self.operation.can_start() {
                return Err(connect_timed_out());
            }
            let result = if let Some(ns) = self.operation.cap.remaining() {
                let remaining = Duration::from_nanos(ns.cast_unsigned());
                if remaining.is_zero() {
                    return Err(connect_timed_out());
                }
                crate::generator::host("use the network", || {
                    TcpStream::connect_timeout(&address, remaining)
                })
            } else {
                crate::generator::host("use the network", || TcpStream::connect(address))
            };
            match result {
                Ok(stream) => {
                    // The operation owns the socket until its live consumer
                    // takes the result and adopts it into the runtime table.
                    return Ok(IoValue::TcpConnection(stream));
                }
                Err(error) => last_error = error,
            }
        }
        Err(IoFailure::from_io("connect TCP", &last_error))
    }
}

fn connect_timed_out() -> IoFailure {
    super::deadline::timed_out("connect TCP")
}

unsafe extern "C" fn run_connect_job(context: *mut c_void) {
    // SAFETY: successful pool admission transfers this unique job to one call.
    let job = unsafe { Box::from_raw(context.cast::<ConnectJob>()) };
    if !job.operation.can_start() {
        return;
    }
    if let Some(detach) = crate::blocking_pool::Detach::current() {
        job.operation.produced_by(detach);
    }
    let result = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| job.run()))
        .unwrap_or_else(|_| Err(IoFailure::invalid("TCP connection worker panicked")));
    crate::blocking_pool::job_finishing();
    job.operation.complete(result);
}

unsafe fn submit(
    pool: Option<*mut HewBlockingPool>,
    waker: *const HewWaker,
    address: Result<String, IoFailure>,
) -> *const HewAsyncIo {
    // SAFETY: the entrypoint lends its descriptor through this call.
    let operation = Arc::new(unsafe { HewAsyncIo::pending(waker, None) });
    if !operation.admit() {
        return Arc::into_raw(operation);
    }
    match (pool, address) {
        (_, Err(error)) => operation.complete(Err(error)),
        _ if crate::shutdown::refuses_new_root_work() => {
            operation.complete(Err(IoFailure::shutting_down("connect TCP")));
        }
        (None, Ok(_)) => operation.complete(Err(IoFailure::invalid(
            "asynchronous TCP connect requires an installed runtime",
        ))),
        (Some(pool), Ok(address)) => {
            if operation.can_start() {
                let job = Box::new(ConnectJob {
                    address,
                    operation: IoProducer::new(Arc::clone(&operation)),
                });
                // SAFETY: the admitted job owns its address and any socket. A
                // caller that gives up detaches it; adoption into the runtime
                // handle table happens only when a live consumer takes success.
                if let Err(job) = unsafe { submit_waiting_owned(pool, run_connect_job, job) } {
                    drop(job);
                    operation.complete(Err(IoFailure::invalid(
                        "TCP connection pool could not accept work",
                    )));
                }
            }
        }
    }
    Arc::into_raw(operation)
}

unsafe fn owned_address(address: *const HewString) -> Result<String, IoFailure> {
    // SAFETY: caller lends a valid managed string, with null representing empty.
    let address = unsafe { string_as_str(address) };
    if address.is_empty() || address.as_bytes().contains(&0) {
        return Err(IoFailure::invalid("TCP address is empty or contains NUL"));
    }
    Ok(address.to_owned())
}

/// Start DNS and connection setup without blocking the caller's worker.
///
/// # Safety
/// `address` is a live borrowed managed string; `waker` is null or a live
/// descriptor. The runtime outlives producer admission.
#[no_mangle]
pub unsafe extern "C" fn hew_async_tcp_connect(
    address: *const HewString,
    waker: *const HewWaker,
) -> *const HewAsyncIo {
    // SAFETY: submission copies the address and retains the borrowed waker.
    unsafe { submit(shared_blocking_pool_opt(), waker, owned_address(address)) }
}
