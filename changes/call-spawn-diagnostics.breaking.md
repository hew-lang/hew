### Behaviour changes

- Tools that match `InvalidOperation` should use the following diagnostic
  codes. The same programs are accepted.

  | Mistake | Diagnostic codes |
  | --- | --- |
  | Taking a function value or applying type arguments | `E_DIRECT_CALL_REQUIRED`, `E_CALLABLE_TYPE_ARGUMENTS` |
  | Supplying defaults, a range step or type arguments to shutdown | `E_TRAIT_IMPL_SIGNATURE`, `E_TYPE_MISMATCH`, `E_INVALID_STDLIB_ARG`, `E_SHUTDOWN_ARG` |
  | Using an extern function outside an unsafe block | `E_UNSAFE_REQUIRED` |
  | Propagating absence or nesting a failing closure's result | `E_OPTION_PROPAGATION`, `E_NESTED_RESULT` |
  | Using an actor operation, observing an actor or calling through a mailbox | `E_RETIRED_ACTOR_BUILTIN`, `E_ACTOR_REQUIRED`, `E_ACTOR_CONTEXT_REQUIRED`, `E_LINK_PARTITION`, `E_MAILBOX_REPLY`, `E_TYPE_ANNOTATION_NEEDED` |
  | Spawning an actor or indexing a child set | `E_SPAWN_TARGET`, `E_NOT_INDEXABLE` |
  | Starting or returning a task, selecting a source or borrowing its inputs | `E_FORK_OPERAND`, `E_TASK_ESCAPE`, `E_SELECT_ARM`, `E_SELECT_BORROW` |

### Native, ABI and wire changes

- Rust clients matching `hew_types::error::TypeErrorKind` exhaustively must
  handle `DirectCallRequired`, `CallableTypeArguments`, `OptionPropagation`,
  `NestedResult`, `RetiredActorBuiltin`, `LinkPartition`, `SpawnTarget`,
  `ForkOperand`, `TaskEscape`, `SelectArm` and `SelectBorrow`.
  Read the code from the diagnostic. These variants carry existing codes
  that were previously embedded in message text.

  | Variants | Codes |
  | --- | --- |
  | `DynSlotSuspends`, `LambdaSelfEscape`, `ActorFieldDeferred` | `E_DYN_SLOT_SUSPENDS`, `E_LAMBDA_SELF_ESCAPE`, `E_ACTOR_FIELD_DEFERRED` |
  | `OptionalChainMutates`, `OptionalChainResult`, `OptionalChainNotOption` | `E_OPTIONAL_CHAIN_MUTATES`, `E_OPTIONAL_CHAIN_RESULT`, `E_OPTIONAL_CHAIN_NOT_OPTION` |
  | `MacroArguments`, `UnknownMacro`, `SourceLocation` | `E_MACRO_ARGUMENTS`, `E_UNKNOWN_MACRO`, `E_SOURCE_LOCATION` |
  | `IncludeNotFound`, `IncludeOutsidePackage`, `IncludeNotUtf8` | `E_INCLUDE_NOT_FOUND`, `E_INCLUDE_OUTSIDE_PACKAGE`, `E_INCLUDE_NOT_UTF8` |
  | `EmbedNeedsType`, `EmbedType`, `EmbedKey`, `EmbedFormat`, `EmbedDecode` | `E_EMBED_NEEDS_TYPE`, `E_EMBED_TYPE`, `E_EMBED_KEY`, `E_EMBED_FORMAT`, `E_EMBED_DECODE` |

  Missing checker metadata now reports `CheckerInvariant` on the internal channel.
