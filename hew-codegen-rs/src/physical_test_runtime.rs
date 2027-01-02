//! Shared runtime imports for the physical JIT oracles.

use inkwell::{execution_engine::ExecutionEngine, module::Module};

/// MCJIT cannot relocate thread-local storage, so a JIT oracle runs with the
/// stack-limit slot as an ordinary global at zero, which no frame is below,
/// and with poll slots of its own that start with a full countdown. Native
/// executables exercise the check and the runtime's slots themselves.
pub(super) fn disable_stack_check_for_jit(llvm: &Module<'_>) {
    use inkwell::values::{AsValueRef, BasicValue};
    for name in [hew_cabi::STACK_LIMIT_SYMBOL, "__hew_stack_limit"] {
        if let Some(slot) = llvm.get_global(name) {
            slot.set_thread_local(false);
            slot.set_linkage(inkwell::module::Linkage::Internal);
            let word = slot.get_value_type().into_int_type();
            slot.set_initializer(&word.const_zero());
        }
    }
    let Some(slots) = llvm.get_global(hew_cabi::POLL_SYMBOL) else {
        return;
    };
    // The slots stop being thread-local, so their address is the global's.
    if let Some(address) = llvm.get_function("llvm.threadlocal.address.p0") {
        use inkwell::llvm_sys::core::{
            LLVMGetFirstUse, LLVMGetUser, LLVMInstructionEraseFromParent, LLVMReplaceAllUsesWith,
        };
        let pointer = slots.as_pointer_value().as_value_ref();
        // SAFETY: each use of the intrinsic is a call instruction yielding the
        // slots' address, which `pointer` now is; it is replaced, then erased.
        unsafe {
            loop {
                let first = LLVMGetFirstUse(address.as_value_ref());
                if first.is_null() {
                    break;
                }
                let call = LLVMGetUser(first);
                LLVMReplaceAllUsesWith(call, pointer);
                LLVMInstructionEraseFromParent(call);
            }
        }
        // SAFETY: the intrinsic declaration has no uses left.
        unsafe { address.delete() };
    }
    slots.set_thread_local(false);
    slots.set_linkage(inkwell::module::Linkage::Internal);
    let record = slots.get_value_type().into_struct_type();
    let i32t = llvm.get_context().i32_type();
    slots.set_initializer(
        &record.const_named_struct(&[
            i32t.const_int(u64::from(hew_mir::SAFEPOINT_BUDGET), false)
                .as_basic_value_enum(),
            i32t.const_zero().as_basic_value_enum(),
            llvm.get_context()
                .ptr_type(inkwell::AddressSpace::default())
                .const_null()
                .as_basic_value_enum(),
        ]),
    );
}

/// Bind the actual runtime ABI shared by the physical JIT oracles.
pub(super) fn bind_runtime<'ctx>(llvm: &Module<'ctx>, engine: &ExecutionEngine<'ctx>) {
    // JIT oracles run the lowered module before object emission fills the
    // native symbol table. Give its image-relative lookup an empty valid table.
    static EMPTY_SYMTAB: std::sync::OnceLock<Vec<u8>> = std::sync::OnceLock::new();
    if let Some(table) = llvm.get_global(hew_debug_abi::SYMTAB_SYMBOL) {
        let bytes = EMPTY_SYMTAB.get_or_init(|| hew_debug_abi::TableWriter::symtab(&[]).0);
        engine.add_global_mapping(&table, bytes.as_ptr() as usize);
    }
    macro_rules! bind {
        ($($module:ident :: $name:ident),* $(,)?) => {$({
            if let Some(function) = llvm.get_function(stringify!($name)) {
                engine.add_global_mapping(&function, hew_runtime::$module::$name as *const () as usize);
            }
        })*};
    }
    macro_rules! bind_budget {
        ($($module:ident :: $name:ident),* $(,)?) => {$({
            if let Some(function) = llvm.get_function(stringify!($name)) {
                engine.add_global_mapping(&function, hew_runtime::owned_value_budget::$module::$name as *const () as usize);
            }
        })*};
    }
    if let Some(function) = llvm.get_function("hew_budget_release_backing") {
        engine.add_global_mapping(
            &function,
            hew_runtime::owned_value_budget::hew_budget_release_backing as *const () as usize,
        );
    }
    // A JIT module's tables die with its engine, but a registration would
    // outlive it in the process-wide runtime. Oracles keep the link-time
    // tables instead.
    extern "C" fn keep_link_time_tables(
        _version: *const std::ffi::c_char,
        _files: *const u8,
        _sites: *const u8,
        _symbols: *const u8,
        _has_debug_info: *const u8,
    ) {
    }
    for (name, address) in [
        (
            "hew_image_register",
            keep_link_time_tables as *const () as usize,
        ),
        (
            "hew_code_root_acquire",
            hew_cabi::code::hew_code_root_acquire as *const () as usize,
        ),
        (
            "hew_code_root_release",
            hew_cabi::code::hew_code_root_release as *const () as usize,
        ),
    ] {
        if let Some(function) = llvm.get_function(name) {
            engine.add_global_mapping(&function, address);
        }
    }
    bind_budget!(
        frame::hew_managed_visit_invocation,
        copying::hew_budget_clone_begin,
        copying::hew_budget_clone_end,
        copying::hew_budget_abandon_copy,
        materialize::hew_budget_acquire_alias,
        materialize::hew_budget_materialize_begin,
        materialize::hew_budget_materialize_commit,
        materialize::hew_budget_materialize_abort,
        materialize::hew_budget_materialize_overflow,
        materialize::hew_budget_string_literal,
        materialize::hew_budget_publish_value,
        visit::hew_managed_visit_backing,
        visit::hew_managed_visit_string,
        visit::hew_managed_visit_bytes,
        visit::hew_managed_visit_vector,
        visit::hew_managed_visit_map,
        visit::hew_managed_visit_set,
        visit::hew_managed_visit_callable,
        visit::hew_managed_visit_shared,
        visit::hew_managed_visit_dynamic,
        visit::hew_managed_visit_shared_dynamic,
    );
    bind!(
        stack_limit::hew_stack_check,
        turn_poll::hew_stackful_poll,
        turn_poll::hew_stackful_publish,
        turn_poll::hew_stackful_suppress,
        io_deadline::hew_io_deadline_enter,
        io_deadline::hew_io_deadline_leave,
        async_io::hew_async_blocking_on,
        async_io::hew_async_io_cleanup_status,
        async_io::hew_async_offload,
        async_io::hew_async_io_cancel,
        async_io::hew_async_io_free,
        async_io::hew_async_io_restore_error,
        async_io::hew_async_io_status,
        async_io::hew_async_io_take_offload,
        stream_error::hew_stream_last_error_kind,
        stream_error::hew_stream_last_offload_started,
        turn_poll::hew_stackful_wait_begin,
        turn_poll::hew_stackful_wait,
        turn_poll::hew_stackful_wait_end,
        turn_poll::hew_stackful_close_enter,
        turn_poll::hew_stackful_close_leave,
        release_walker::hew_managed_visit_release_driver_slot,
        bytes::hew_bytes_literal_capacity,
        bytes::hew_bytes_push_checked,
        bytes::hew_bytes_append_checked,
        bytes::hew_bytes_pop_checked,
        bytes::hew_bytes_set_checked,
        bytes::hew_bytes_clear_managed,
        bytes::hew_bytes_drop_managed,
        string::hew_string_append_checked,
        string::hew_string_push_checked,
        string::hew_string_cursor_step,
        string::hew_string_cursor_step_back,
        string::hew_string_append_i64_checked,
        string::hew_string_append_u64_checked,
        string::hew_string_append_f64_checked,
        string::hew_string_append_bool_checked,
        string::hew_string_append_literal_checked,
        string::hew_string_clear_managed,
        string::hew_string_drop_managed,
        release_walker::hew_release_driver_new,
        release_walker::hew_release_leave,
        release_walker::hew_release_value_begin,
        release_walker::hew_release_unpublished,
        release_walker::hew_release_driver_poll,
        release_walker::hew_release_driver_fault,
        release_walker::hew_release_driver_free,
        release_walker::hew_variant_free_walk,
        shared_node::hew_variant_retain,
        shared_node::hew_variant_retain_payload,
        shared_node::hew_variant_release_shared,
        variant_walk::hew_variant_walk,
        hashmap::hew_hashmap_new_with_layout_checked,
        hashmap::hew_hashmap_keys_layout_checked,
        hashmap::hew_hashmap_values_layout_checked,
        hashmap::hew_hashmap_entries_layout_checked,
        hashmap::hew_hashmap_probe_get_clone_checked,
        hashmap::hew_hashmap_probe_insert_clone_checked,
        hashmap::hew_hashmap_probe_insert_take_checked,
        hashset::hew_hashset_new_with_layout_checked,
        hashset::hew_hashset_to_vec_layout_checked,
        hashmap::hew_hashset_probe_insert_clone_checked,
        hashmap::hew_hashset_probe_insert_take_checked,
        cont::hew_cont_frame_alloc,
        cont::hew_cont_frame_free,
        cont::hew_cont_resume,
        cont::hew_cont_destroy,
        coro_root::hew_coro_run_hook,
        coro_root::hew_coro_run_root,
        coro_state::hew_coro_safepoint,
        coro_state::hew_coro_safepoint_budget,
        coro_state::hew_coro_safepoint_suppress,
        coro_state::hew_coro_safepoint_restore,
        coro_state::hew_coro_state_init_construction,
        coro_state::hew_coro_state_rc_sweep,
        coro_state::hew_coro_state_cleanup_child,
        coro_state::hew_coro_state_tail_cleanup_child,
        coro_state::hew_coro_state_set_cleanup_fault,
        coro_state::hew_coro_state_free,
        coro_state::hew_coro_state_waker,
        coro_state::hew_coro_state_status,
        coro_state::hew_coro_state_private_status,
        coro_state::hew_coro_state_is_cancelled,
        coro_state::hew_coro_state_cancel_code,
        coro_state::hew_coro_state_finish,
        coro_sleep::hew_coro_sleep_new,
        coro_sleep::hew_coro_sleep_until_new,
        coro_sleep::hew_coro_sleep_status,
        coro_sleep::hew_coro_sleep_free,
        turn_wait::hew_turn_waits,
        turn_wait::hew_turn_sleeps,
        print::hew_print_value,
        string::hew_string_hash,
        string::hew_string_equals,
        string::hew_string_is_empty,
        string::hew_string_literal_new,
        string::hew_string_clone,
        string::hew_string_concat,
        string::hew_string_drop,
        string::hew_string_length,
        string::hew_string_byte_length,
        string::hew_string_to_uppercase,
        string::hew_string_to_bytes,
        string::hew_string_to_bytes_owned,
        bytes::hew_bytes_eq,
        bytes::hew_bytes_hash,
        bytes::hew_bytes_clone_ref,
        bytes::hew_bytes_drop,
        bytes::hew_bytes_len,
        bytes::hew_bytes_literal_new,
        bytes::hew_bytes_push_owned,
        hashmap::hew_hashmap_new_with_layout,
        hashmap::hew_hashmap_free_layout,
        hashmap::hew_hashmap_clone_layout,
        hashmap::hew_hashmap_cursor_next_layout,
        hashmap::hew_hashmap_clear_checked,
        hashmap::hew_hashmap_probe_open_slot_checked_layout,
        hashmap::hew_hashmap_refill_slot_layout,
        hashmap::hew_hashmap_probe_remove_take_checked,
        hashmap::hew_hashset_probe_remove_checked,
        vec::hew_vec_is_unique,
        hashmap::hew_hashmap_probe_begin,
        hashmap::hew_hashmap_find,
        hashmap::hew_hashmap_probe_ready,
        hashmap::hew_hashmap_probe_step,
        hashmap::hew_hashmap_probe_left,
        hashmap::hew_hashmap_probe_right,
        hashmap::hew_hashmap_probe_hash_state,
        hashmap::hew_hashmap_probe_submit_hash,
        hashmap::hew_hashmap_probe_submit_eq,
        hashmap::hew_hashmap_probe_free,
        hashmap::hew_hashmap_probe_value,
        render_walk::hew_render_walk,
        render_walk::hew_render_walk_member,
        render_walk::hew_render_walk_text,
        value_walk::hew_value_walk,
        value_walk::hew_value_walk_enter,
        hashmap::hew_hashmap_probe_contains,
        hashmap::hew_hashmap_probe_insert_clone,
        hashmap::hew_hashmap_probe_insert_take_entry,
        hashmap::hew_hashmap_probe_get_clone,
        hashmap::hew_hashmap_probe_get_borrow,
        hashmap::hew_hashmap_probe_remove_take,
        hashset::hew_hashset_probe_begin,
        hashmap::hew_hashset_probe_insert_take,
        hashmap::hew_hashset_probe_remove,
        hashmap::hew_hashmap_free_layout_walk,
        hashmap::hew_hashmap_len_layout,
        hashmap::hew_hashmap_iter_new_layout,
        hashmap::hew_hashmap_iter_next_layout,
        hashmap::hew_hashmap_iter_free_layout,
        hashset::hew_hashset_new_with_layout,
        hashset::hew_hashset_free_layout,
        hashset::hew_hashset_free_layout_walk,
        hashset::hew_hashset_clone_layout,
        hashset::hew_hashset_len_layout,
        hashset::hew_hashset_iter_new_layout,
        hashset::hew_hashset_iter_next_layout,
        hashset::hew_hashset_iter_free_layout,
        vec::hew_vec_new_with_elem_layout,
        vec::hew_vec_push_managed,
        vec::hew_vec_open_slot,
        vec::hew_vec_refill_slot,
        vec::hew_vec_make_unique_managed,
        vec::hew_vec_set_managed,
        vec::hew_vec_append_managed,
        vec::hew_vec_get_clone_managed,
        vec::hew_vec_make_unique,
        vec::hew_vec_free_owned,
        vec::hew_vec_free_owned_walk,
        vec::hew_array_free,
        vec::hew_array_free_walk,
        vec::hew_vec_clone_owned,
        vec::hew_vec_push_owned,
        vec::hew_vec_push_owned_move,
        vec::hew_vec_set_owned,
        vec::hew_vec_set_owned_move,
        vec::hew_vec_set_owned_release,
        vec::hew_vec_set_owned_move_release,
        vec::hew_vec_swap,
        vec::hew_vec_clear_release,
        vec::hew_vec_get_owned,
        vec::hew_vec_len,
        callable::hew_callable_env_alloc,
        callable::hew_callable_clone,
        callable::hew_callable_drop,
        callable::hew_callable_release,
        release_walker::hew_release_fault_begin,
        release_walker::hew_release_fault_end,
        release_walker::hew_release_sync,
        release_walker::hew_release_next,
        release_walker::hew_release_poll,
        release_walker::hew_release_layout,
        release_walker::hew_release_finish,
        release_walker::hew_vec_release_begin,
        release_walker::hew_array_release_begin,
        release_walker::hew_hashmap_release_begin,
        hashset::hew_hashset_release_begin,
        callable::hew_callable_release_begin,
        trait_object::hew_trait_object_release_begin,
        trait_object::hew_dyn_box_alloc,
        trait_object::hew_dyn_box_release,
        trait_object::hew_dyn_shared_alloc,
        trait_object::hew_dyn_shared_retain,
        trait_object::hew_dyn_shared_detach,
        trait_object::hew_dyn_shared_drop,
        trait_object::hew_dyn_shared_release,
        trait_object::hew_dyn_shared_release_begin,
        rc::hew_rc_drop_walk,
        rc::hew_rc_release_begin,
        hashmap::hew_hashmap_clear_release,
        hashset::hew_hashset_clear_release,
        mailbox::hew_msg_envelope_release,
        cow_envelope::hew_msg_envelope_release_begin,
        fault::hew_fault_from_cancellation,
        fault::hew_fault_new,
        fault::hew_fault_new_bounds,
        fault::hew_fault_new_linked_exit,
        fault::hew_fault_code,
        fault::hew_fault_new_panic,
        fault::hew_fault_combine,
        fault::hew_fault_drop,
        fault::hew_fault_report,
        fault::hew_fault_report_entry,
        fault::hew_fault_rethrow_construction,
        fault::hew_fault_set_site,
        fault::hew_fault_set_site_in_image,
        actor_call_native::hew_actor_call_failure,
        actor_caller::hew_call_set_stage,
        call_metadata::hew_call_trace,
        call_metadata::hew_meta_get,
        call_metadata::hew_meta_set,
        call_metadata::hew_meta_register,
        io_deadline::hew_deadline_remaining,
        failure_snapshot::hew_failure_snapshot_kind,
        failure_snapshot::hew_failure_snapshot_trap,
        failure_snapshot::hew_failure_snapshot_stage,
        failure_snapshot::hew_failure_snapshot_message,
        failure_snapshot::hew_failure_refusal_reason,
        failure_snapshot::hew_failure_snapshot_has_site,
        failure_snapshot::hew_failure_snapshot_site_file,
        failure_snapshot::hew_failure_snapshot_site_line,
        failure_snapshot::hew_failure_snapshot_site_column,
        failure_snapshot::hew_failure_snapshot_frame_count,
        failure_snapshot::hew_failure_snapshot_frame_function,
        failure_snapshot::hew_failure_snapshot_frame_has_site,
        failure_snapshot::hew_failure_snapshot_frame_file,
        failure_snapshot::hew_failure_snapshot_frame_line,
        failure_snapshot::hew_failure_snapshot_frame_repeat,
        failure_snapshot::hew_failure_try_adopt,
        failure_snapshot::hew_failure_drop_unaccounted,
        failure_snapshot::hew_failure_free_unaccounted_trace,
        vec::hew_vec_try_new_with_elem_layout_capacity,
        fault::hew_fault_trap,
        exit_status::hew_process_exit_byte,
        shutdown_signal::hew_main_signals_start,
        actor_native::hew_actor_dispatch_set_fault,
        actor_native::hew_actor_coro_state_new,
        actor_native::hew_actor_coro_finish,
        actor_native::hew_actor_coro_bind_stream,
        channel_core::hew_actor_stream_request,
        channel_core::hew_actor_stream_poll_release,
        channel_core::hew_actor_stream_result,
        actor_native::hew_actor_wait_new,
        actor_native::hew_actor_wait_poll,
        actor_native::hew_actor_wait_take_fault,
        actor_native::hew_actor_wait_free,
        actor_native::hew_actor_payload_alloc,
        actor_native::hew_native_runtime_finish,
        actor::hew_actor_construct_native,
        mailbox::hew_actor_mailbox_limits,
        actor::hew_actor_publish_native,
        actor::hew_actor_abort_construction,
        actor_names::hew_actor_register_type,
        scheduler::hew_sched_init,
        coro_state::hew_coro_state_token,
        coro_state::hew_coro_state_enter_token,
        coro_state::hew_coro_state_leave_token,
        cont::hew_cont_done,
        task_scope::hew_task_scope_cancel_token,
    );
    extern "C" {
        fn hew_actor_handle_release();
        fn hew_actor_prepare_managed_state();
        fn hew_actor_wait_edge_new_for_wait();
        fn hew_actor_wait_edge_prepare();
        fn hew_actor_wait_edge_pending();
        fn hew_actor_wait_edge_free();
    }
    for (name, address) in [
        (
            "hew_actor_handle_release",
            hew_actor_handle_release as *const () as usize,
        ),
        (
            "hew_actor_prepare_managed_state",
            hew_actor_prepare_managed_state as *const () as usize,
        ),
        (
            "hew_actor_wait_edge_new_for_wait",
            hew_actor_wait_edge_new_for_wait as *const () as usize,
        ),
        (
            "hew_actor_wait_edge_prepare",
            hew_actor_wait_edge_prepare as *const () as usize,
        ),
        (
            "hew_actor_wait_edge_pending",
            hew_actor_wait_edge_pending as *const () as usize,
        ),
        (
            "hew_actor_wait_edge_free",
            hew_actor_wait_edge_free as *const () as usize,
        ),
        (
            "hew_checked_scope_new",
            hew_runtime::task_scope::checked::hew_checked_scope_new as *const () as usize,
        ),
        (
            "hew_checked_scope_deadline",
            hew_runtime::task_scope::checked::hew_checked_scope_deadline as *const () as usize,
        ),
        (
            "hew_checked_scope_close",
            hew_runtime::task_scope::checked::hew_checked_scope_close as *const () as usize,
        ),
        (
            "hew_actor_reply_direct_native",
            hew_runtime::reply_channel::native::hew_actor_reply_direct_native as *const () as usize,
        ),
    ] {
        if let Some(function) = llvm.get_function(name) {
            engine.add_global_mapping(&function, address);
        }
    }
}
