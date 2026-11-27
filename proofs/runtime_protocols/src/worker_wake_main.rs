fn main() {
    hew_runtime_protocol_verification::verify_worker_wake(std::env::args().nth(1).as_deref());
}
