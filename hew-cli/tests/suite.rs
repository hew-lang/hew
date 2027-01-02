//! The integration tests that need no program of their own. CI builds, packs and
//! unpacks every test program, so a new file belongs here unless a Make target
//! or a CI job selects it by name.

use hew_pkg::signing::compute_fingerprint;

mod support;

#[path = "../../hew-pkg/tests/support/ed25519_key.rs"]
mod ed25519_key;

#[path = "suite/actor_activity_e2e.rs"]
mod actor_activity_e2e;
#[path = "suite/actor_budget_results_e2e.rs"]
mod actor_budget_results_e2e;
#[path = "suite/actor_fault_isolation_e2e.rs"]
mod actor_fault_isolation_e2e;
#[path = "suite/actor_request_allocations_e2e.rs"]
mod actor_request_allocations_e2e;
#[path = "suite/actor_resource_opaque_state.rs"]
mod actor_resource_opaque_state;
#[path = "suite/affine_record_clone_reject.rs"]
mod affine_record_clone_reject;
#[path = "suite/affine_resource_carrier_boundaries.rs"]
mod affine_resource_carrier_boundaries;
#[path = "suite/artifact_platform_neutrality_selftest.rs"]
mod artifact_platform_neutrality_selftest;
#[path = "suite/await_e2e.rs"]
mod await_e2e;
#[path = "suite/bare_variant_e2e.rs"]
mod bare_variant_e2e;
#[path = "suite/batch_e2e.rs"]
mod batch_e2e;
#[path = "suite/block_statement_e2e.rs"]
mod block_statement_e2e;
#[path = "suite/branch_divergent_return_drop_ir.rs"]
mod branch_divergent_return_drop_ir;
#[path = "suite/build_args_e2e.rs"]
mod build_args_e2e;
#[path = "suite/build_host_e2e.rs"]
mod build_host_e2e;
#[path = "suite/build_info_e2e.rs"]
mod build_info_e2e;
#[path = "suite/c_scalar_widening_ir.rs"]
mod c_scalar_widening_ir;
#[path = "suite/cancel_close_fault_e2e.rs"]
mod cancel_close_fault_e2e;
#[path = "suite/check_deep_gates_e2e.rs"]
mod check_deep_gates_e2e;
#[path = "suite/check_generic_chain_cost.rs"]
mod check_generic_chain_cost;
#[path = "suite/cli_broken_pipe_no_abort.rs"]
mod cli_broken_pipe_no_abort;
#[path = "suite/cli_contract_e2e.rs"]
mod cli_contract_e2e;
#[path = "suite/cli_lookup_e2e.rs"]
mod cli_lookup_e2e;
#[path = "suite/closed_worker.rs"]
mod closed_worker;
#[path = "suite/cluster_scale_e2e.rs"]
mod cluster_scale_e2e;
#[path = "suite/collection_lookup_allocations_e2e.rs"]
mod collection_lookup_allocations_e2e;
#[path = "suite/compile_links_runtime.rs"]
mod compile_links_runtime;
#[path = "suite/compile_wasm_parity.rs"]
mod compile_wasm_parity;
#[path = "suite/compiler_inspection_e2e.rs"]
mod compiler_inspection_e2e;
#[path = "suite/conditional_ask_return_ownership.rs"]
mod conditional_ask_return_ownership;
#[path = "suite/const_evaluation_e2e.rs"]
mod const_evaluation_e2e;
#[path = "suite/consuming_call_owner_transfer_e2e.rs"]
mod consuming_call_owner_transfer_e2e;
#[path = "suite/coro_thread_fence_e2e.rs"]
mod coro_thread_fence_e2e;
#[path = "suite/cost_model_e2e.rs"]
mod cost_model_e2e;
#[path = "suite/cross_target_e2e.rs"]
mod cross_target_e2e;
#[path = "suite/defer_move_state_e2e.rs"]
mod defer_move_state_e2e;
#[path = "suite/descriptor_readiness_e2e.rs"]
mod descriptor_readiness_e2e;
#[path = "suite/diag_channels.rs"]
mod diag_channels;
#[path = "suite/diagnostic_source_e2e.rs"]
mod diagnostic_source_e2e;
#[path = "suite/diagnostic_suggestion_truth_e2e.rs"]
mod diagnostic_suggestion_truth_e2e;
#[path = "suite/diagnostics_cascade_e2e.rs"]
mod diagnostics_cascade_e2e;
#[path = "suite/direct_handler_e2e.rs"]
mod direct_handler_e2e;
#[path = "suite/directory_module_demo.rs"]
mod directory_module_demo;
#[path = "suite/directory_module_entry_spelling.rs"]
mod directory_module_entry_spelling;
#[path = "suite/distributed_two_process_e2e.rs"]
mod distributed_two_process_e2e;
#[path = "suite/doc_e2e.rs"]
mod doc_e2e;
#[path = "suite/doc_stdlib_e2e.rs"]
mod doc_stdlib_e2e;
#[path = "suite/empty_enum_e2e.rs"]
mod empty_enum_e2e;
#[path = "suite/error_pages_e2e.rs"]
mod error_pages_e2e;
#[path = "suite/eval_e2e.rs"]
mod eval_e2e;
#[path = "suite/eval_lines.rs"]
mod eval_lines;
#[path = "suite/every_wait_e2e.rs"]
mod every_wait_e2e;
#[path = "suite/extern_ownership_double_release_e2e.rs"]
mod extern_ownership_double_release_e2e;
#[path = "suite/ffi_link_e2e.rs"]
mod ffi_link_e2e;
#[path = "suite/fmt_directory_e2e.rs"]
mod fmt_directory_e2e;
#[path = "suite/fmt_stdin_e2e.rs"]
mod fmt_stdin_e2e;
#[path = "suite/frontend_completion_e2e.rs"]
mod frontend_completion_e2e;
#[path = "suite/frontend_pipeline_parity_e2e.rs"]
mod frontend_pipeline_parity_e2e;
#[path = "suite/funcupdate_consume_semantics.rs"]
mod funcupdate_consume_semantics;
#[path = "suite/generate_e2e.rs"]
mod generate_e2e;
#[path = "suite/generic_hashmap_affine_clone_reject.rs"]
mod generic_hashmap_affine_clone_reject;
#[path = "suite/generic_monomorphization_e2e.rs"]
mod generic_monomorphization_e2e;
#[path = "suite/identity_authority_vertical_slice.rs"]
mod identity_authority_vertical_slice;
#[path = "suite/identity_monitor_leak_oracle.rs"]
mod identity_monitor_leak_oracle;
#[path = "suite/init_scaffold_e2e.rs"]
mod init_scaffold_e2e;
#[path = "suite/ipnet_oracle_e2e.rs"]
mod ipnet_oracle_e2e;
#[path = "suite/is_value_type_reject_e2e.rs"]
mod is_value_type_reject_e2e;
#[path = "suite/json_diagnostics_e2e.rs"]
mod json_diagnostics_e2e;
#[path = "suite/lambda_pid_actor_state_drop.rs"]
mod lambda_pid_actor_state_drop;
#[path = "suite/leak_harness_fail_closed.rs"]
mod leak_harness_fail_closed;
#[path = "suite/lifecycle_identity_e2e.rs"]
mod lifecycle_identity_e2e;
#[path = "suite/lint_pass_e2e.rs"]
mod lint_pass_e2e;
#[path = "suite/lldb_paths_e2e.rs"]
mod lldb_paths_e2e;
#[path = "suite/machine_e2e.rs"]
mod machine_e2e;
#[path = "suite/machine_event_send_e2e.rs"]
mod machine_event_send_e2e;
#[path = "suite/machine_transition_watch_e2e.rs"]
mod machine_transition_watch_e2e;
#[path = "suite/main_entry_exit.rs"]
mod main_entry_exit;
#[path = "suite/map_probe_cleanup_e2e.rs"]
mod map_probe_cleanup_e2e;
#[path = "suite/module_membership_e2e.rs"]
mod module_membership_e2e;
#[path = "suite/module_type_identity_e2e.rs"]
mod module_type_identity_e2e;
#[path = "suite/native_actor_e2e.rs"]
mod native_actor_e2e;
#[path = "suite/native_affine_vector_e2e.rs"]
mod native_affine_vector_e2e;
#[path = "suite/native_generator_e2e.rs"]
mod native_generator_e2e;
#[path = "suite/native_io_e2e.rs"]
mod native_io_e2e;
#[path = "suite/native_join_e2e.rs"]
mod native_join_e2e;
#[path = "suite/native_loop_e2e.rs"]
mod native_loop_e2e;
#[path = "suite/native_manifest_e2e.rs"]
mod native_manifest_e2e;
#[path = "suite/native_print_e2e.rs"]
mod native_print_e2e;
#[path = "suite/native_select_e2e.rs"]
mod native_select_e2e;
#[path = "suite/native_string_e2e.rs"]
mod native_string_e2e;
#[path = "suite/native_task_e2e.rs"]
mod native_task_e2e;
#[path = "suite/native_task_result_e2e.rs"]
mod native_task_result_e2e;
#[path = "suite/native_tcp_e2e.rs"]
mod native_tcp_e2e;
#[path = "suite/needless_range_loop_suggestion_e2e.rs"]
mod needless_range_loop_suggestion_e2e;
#[path = "suite/newcomer_diagnostics_e2e.rs"]
mod newcomer_diagnostics_e2e;
#[path = "suite/node_identity.rs"]
mod node_identity;
#[path = "suite/node_protocol_codec_e2e.rs"]
mod node_protocol_codec_e2e;
#[path = "suite/object_cache.rs"]
mod object_cache;
#[path = "suite/observe_record_e2e.rs"]
mod observe_record_e2e;
#[path = "suite/observe_string_result_ownership.rs"]
mod observe_string_result_ownership;
#[path = "suite/opaque_close_release_refusal_e2e.rs"]
mod opaque_close_release_refusal_e2e;
#[path = "suite/opaque_resource_close_counterfactual.rs"]
mod opaque_resource_close_counterfactual;
#[path = "suite/opaque_resource_vec_containment.rs"]
mod opaque_resource_vec_containment;
#[path = "suite/output_order_e2e.rs"]
mod output_order_e2e;
#[path = "suite/package_mode_e2e.rs"]
mod package_mode_e2e;
#[path = "suite/panic_main_unwind_e2e.rs"]
mod panic_main_unwind_e2e;
#[path = "suite/parked_turn_memory_e2e.rs"]
mod parked_turn_memory_e2e;
#[path = "suite/pattern_lowering_e2e.rs"]
mod pattern_lowering_e2e;
#[path = "suite/physical_defer_e2e.rs"]
mod physical_defer_e2e;
#[path = "suite/physical_native_e2e.rs"]
mod physical_native_e2e;
#[path = "suite/physical_resources_e2e.rs"]
mod physical_resources_e2e;
#[path = "suite/pipe_recv_e2e.rs"]
mod pipe_recv_e2e;
#[path = "suite/pipe_send_shutdown_e2e.rs"]
mod pipe_send_shutdown_e2e;
#[path = "suite/pkg_key_register_e2e.rs"]
mod pkg_key_register_e2e;
#[path = "suite/pkg_path_dependency_e2e.rs"]
mod pkg_path_dependency_e2e;
#[path = "suite/pkg_path_project_dir.rs"]
mod pkg_path_project_dir;
#[path = "suite/pkg_publish_fail_closed_e2e.rs"]
mod pkg_publish_fail_closed_e2e;
#[path = "suite/pkg_resolver_e2e.rs"]
mod pkg_resolver_e2e;
#[path = "suite/pkg_update_e2e.rs"]
mod pkg_update_e2e;
#[path = "suite/plain_messages_e2e.rs"]
mod plain_messages_e2e;
#[path = "suite/primitive_direct_fmt_parity_e2e.rs"]
mod primitive_direct_fmt_parity_e2e;
#[path = "suite/program_cache_e2e.rs"]
mod program_cache_e2e;
#[path = "suite/query_cow_e2e.rs"]
mod query_cow_e2e;
#[path = "suite/quic_service_smoke_e2e.rs"]
mod quic_service_smoke_e2e;
#[path = "suite/rc_allocations_e2e.rs"]
mod rc_allocations_e2e;
#[path = "suite/ready_reads_e2e.rs"]
mod ready_reads_e2e;
#[path = "suite/record_builtin_handle_overwrite_failclosed.rs"]
mod record_builtin_handle_overwrite_failclosed;
#[path = "suite/request_costs_e2e.rs"]
mod request_costs_e2e;
#[path = "suite/reserved_type_shadow_identity.rs"]
mod reserved_type_shadow_identity;
#[path = "suite/resource_close_consumes_use_after_close_reject.rs"]
mod resource_close_consumes_use_after_close_reject;
#[path = "suite/resource_marker_applicability_reject.rs"]
mod resource_marker_applicability_reject;
#[path = "suite/returned_record_projected_string_payload.rs"]
mod returned_record_projected_string_payload;
#[path = "suite/run_cleanup.rs"]
mod run_cleanup;
#[path = "suite/run_e2e.rs"]
mod run_e2e;
#[path = "suite/run_signal_e2e.rs"]
mod run_signal_e2e;
#[path = "suite/schedule_lag_e2e.rs"]
mod schedule_lag_e2e;
#[path = "suite/semantic_native_e2e.rs"]
mod semantic_native_e2e;
#[path = "suite/server_end_e2e.rs"]
mod server_end_e2e;
#[path = "suite/show_costs_e2e.rs"]
mod show_costs_e2e;
#[path = "suite/show_stack_hints_e2e.rs"]
mod show_stack_hints_e2e;
#[path = "suite/shutdown_drain_e2e.rs"]
mod shutdown_drain_e2e;
#[path = "suite/sort_complexity_e2e.rs"]
mod sort_complexity_e2e;
#[path = "suite/stackful_poll_cancel_e2e.rs"]
mod stackful_poll_cancel_e2e;
#[path = "suite/std_path_glob_ownership_ir.rs"]
mod std_path_glob_ownership_ir;
#[path = "suite/stdin_wait_e2e.rs"]
mod stdin_wait_e2e;
#[path = "suite/string_concat_allocations_e2e.rs"]
mod string_concat_allocations_e2e;
#[path = "suite/supervisor_init_args_e2e.rs"]
mod supervisor_init_args_e2e;
#[path = "suite/symbolize_e2e.rs"]
mod symbolize_e2e;
#[path = "suite/task_entry_composite_cancel_e2e.rs"]
mod task_entry_composite_cancel_e2e;
#[path = "suite/task_turn_base_e2e.rs"]
mod task_turn_base_e2e;
#[path = "suite/test_runner_e2e.rs"]
mod test_runner_e2e;
#[path = "suite/transport_reads.rs"]
mod transport_reads;
#[path = "suite/unicode_punctuation_wasi_e2e.rs"]
mod unicode_punctuation_wasi_e2e;
#[path = "suite/version_and_completions_e2e.rs"]
mod version_and_completions_e2e;
#[path = "suite/visibility_enforcement_e2e.rs"]
mod visibility_enforcement_e2e;
#[path = "suite/wasi_crypto_e2e.rs"]
mod wasi_crypto_e2e;
#[path = "suite/watch_saves.rs"]
mod watch_saves;
#[path = "suite/windows_ctrl_c_e2e.rs"]
mod windows_ctrl_c_e2e;
#[path = "suite/wire_check_e2e.rs"]
mod wire_check_e2e;
#[path = "suite/wire_optional_option_admission_e2e.rs"]
mod wire_optional_option_admission_e2e;
#[path = "suite/work_share_e2e.rs"]
mod work_share_e2e;
