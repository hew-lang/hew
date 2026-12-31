//! The integration tests of this crate, in one program: each program would hold
//! its own copy of the compiler stages below it.

#[path = "support/checked.rs"]
mod checked;

#[path = "suite/actor_bodies.rs"]
mod actor_bodies;
#[path = "suite/admission.rs"]
mod admission;
#[path = "suite/aggregate_places.rs"]
mod aggregate_places;
#[path = "suite/borrowed_aggregates.rs"]
mod borrowed_aggregates;
#[path = "suite/callable_field_consumption.rs"]
mod callable_field_consumption;
#[path = "suite/callable_values.rs"]
mod callable_values;
#[path = "suite/capture_projection.rs"]
mod capture_projection;
#[path = "suite/cleanup_ladder.rs"]
mod cleanup_ladder;
#[path = "suite/collection_faults.rs"]
mod collection_faults;
#[path = "suite/consuming_loop_exits.rs"]
mod consuming_loop_exits;
#[path = "suite/content_transfer.rs"]
mod content_transfer;
#[path = "suite/defer_regions.rs"]
mod defer_regions;
#[path = "suite/demand.rs"]
mod demand;
#[path = "suite/dyn_dispatch.rs"]
mod dyn_dispatch;
#[path = "suite/element_loans.rs"]
mod element_loans;
#[path = "suite/encoding_values.rs"]
mod encoding_values;
#[path = "suite/entry.rs"]
mod entry;
#[path = "suite/file_resources.rs"]
mod file_resources;
#[path = "suite/fixed_arrays.rs"]
mod fixed_arrays;
#[path = "suite/generic_trait_calls.rs"]
mod generic_trait_calls;
#[path = "suite/local_places.rs"]
mod local_places;
#[path = "suite/long_chains.rs"]
mod long_chains;
#[path = "suite/lower_aggregates.rs"]
mod lower_aggregates;
#[path = "suite/lower_calls.rs"]
mod lower_calls;
#[path = "suite/lower_owned.rs"]
mod lower_owned;
#[path = "suite/lower_tuples.rs"]
mod lower_tuples;
#[path = "suite/lower_variants.rs"]
mod lower_variants;
#[path = "suite/map_values.rs"]
mod map_values;
#[path = "suite/model_completion.rs"]
mod model_completion;
#[path = "suite/operand_adoption.rs"]
mod operand_adoption;
#[path = "suite/optimize_cfg.rs"]
mod optimize_cfg;
#[path = "suite/ownership_refusals.rs"]
mod ownership_refusals;
#[path = "suite/process_exit.rs"]
mod process_exit;
#[path = "suite/runtime_places.rs"]
mod runtime_places;
#[path = "suite/runtime_variant_results.rs"]
mod runtime_variant_results;
#[path = "suite/scalar_matches.rs"]
mod scalar_matches;
#[path = "suite/select.rs"]
mod select;
#[path = "suite/sir.rs"]
mod sir;
#[path = "suite/value_calls.rs"]
mod value_calls;
#[path = "suite/var_self_calls.rs"]
mod var_self_calls;
#[path = "suite/vector_iteration.rs"]
mod vector_iteration;
#[path = "suite/vector_values.rs"]
mod vector_values;
