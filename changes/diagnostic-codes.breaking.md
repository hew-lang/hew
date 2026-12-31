### Behaviour changes

#### Compiler diagnostics

**`InvalidOperation` is gone: each mistake has its own code.** Tools should
read the code from the diagnostic, not from the start of its message, and
`hew explain CODE` describes the fix. The same Hew programs are accepted.

| Mistake                                                                                                                       | Diagnostic codes                                                                                                                                                              |
| ----------------------------------------------------------------------------------------------------------------------------- | ----------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| Delivery target, options or named arguments                                                                                   | `E_ACTOR_REQUIRED`, `E_DELIVERY_ARGUMENTS`, `E_NAMED_ARG_UNKNOWN`, `E_NAMED_ARG_DUPLICATE`, `E_NAMED_ARG_MISSING`                                                             |
| Calling a method on a lambda actor view                                                                                       | `E_LAMBDA_ACTOR_SEND` for `.send`, `E_UNDEFINED_METHOD` for other names                                                                                                       |
| Message access, recovery or redirection                                                                                       | `E_DELIVERY_FIELDS`, `E_MESSAGE_RECOVERY`, `E_REQUEST_TARGET`                                                                                                                 |
| Waiting for a reply or combining queued messages                                                                              | `E_COMPLETION_CYCLE`, `E_MAILBOX_REPLY`, `E_COALESCE_KEY`                                                                                                                     |
| Interceptors, lifecycle hooks and periodic handlers                                                                           | `E_ARGUMENT_COUNT`, `E_DUPLICATE_HOOK`, `E_INTERCEPT_SIGNATURE`, `E_HOOK_SIGNATURE`, `E_EVERY_SIGNATURE`, `E_ATTRIBUTE_ARGUMENT`, `E_UNKNOWN_ATTRIBUTE`, `E_INVALID_DURATION` |
| Service types, implementations and wire declarations                                                                          | `E_ACTOR_REQUIRED`, `E_SERVICE_WIRE`, `E_SERVICE_INTERFACE`, `E_SERVICE_HANDLER`, `E_UNDEFINED_TYPE`, `E_SUPERVISOR_CHILD_NOT_SUPERVISABLE`, `E_WIRE_VARIANT_TAG`             |
| Taking a function value or applying type arguments                                                                            | `E_DIRECT_CALL_REQUIRED`, `E_CALLABLE_TYPE_ARGUMENTS`                                                                                                                         |
| Supplying defaults, a range step or type arguments to shutdown                                                                | `E_TRAIT_IMPL_SIGNATURE`, `E_TYPE_MISMATCH`, `E_INVALID_STDLIB_ARG`, `E_SHUTDOWN_ARG`                                                                                         |
| Using an extern function outside an unsafe block                                                                              | `E_UNSAFE_REQUIRED`                                                                                                                                                           |
| Propagating absence or nesting a failing closure's result                                                                     | `E_OPTION_PROPAGATION`, `E_NESTED_RESULT`                                                                                                                                     |
| Using an actor operation, observing an actor or calling through a mailbox                                                     | `E_RETIRED_ACTOR_BUILTIN`, `E_ACTOR_REQUIRED`, `E_ACTOR_CONTEXT_REQUIRED`, `E_LINK_PARTITION`, `E_MAILBOX_REPLY`, `E_TYPE_ANNOTATION_NEEDED`                                  |
| Spawning an actor or indexing a child set                                                                                     | `E_SPAWN_TARGET`, `E_NOT_INDEXABLE`                                                                                                                                           |
| Starting or returning a task, selecting a source or borrowing its inputs                                                      | `E_FORK_OPERAND`, `E_TASK_ESCAPE`, `E_SELECT_ARM`, `E_SELECT_BORROW`                                                                                                          |
| Constraining the wrong type in a `where` clause                                                                               | `E_WHERE_SUBJECT`                                                                                                                                                             |
| Invalid or conflicting trait object bounds, ambiguous associated items or unknown type arguments                              | `E_DYN_BOUND`, `E_ASSOC_ITEM_AMBIGUOUS`, `E_TYPE_ANNOTATION_NEEDED`                                                                                                           |
| Recursive type aliases or associated types                                                                                    | `E_RECURSIVE_ALIAS`                                                                                                                                                           |
| Handwritten implementations of `Drop` or `Machine`                                                                            | `E_DROP_IMPL`, `E_MACHINE_DECLARATION`                                                                                                                                        |
| Unsupported foreign ABI or a type with no C representation                                                                    | `E_EXTERN_ABI`                                                                                                                                                                |
| Invalid C exports, attributes, symbol names or templates                                                                      | `E_HOST_EXPORT`, `E_ATTRIBUTE_ARGUMENT`, `E_DUPLICATE_DEFINITION`, `E_EXTERN_SYMBOL_TEMPLATE`                                                                                 |
| Invalid interface declarations, inheritance or parent names                                                                   | `E_SERVICE_INTERFACE`, `E_DUPLICATE_DEFINITION`, `E_UNDEFINED_TYPE`, `E_AMBIGUOUS_NAME`                                                                                       |
| Invalid child set member type or assignment target                                                                            | `E_ACTOR_REQUIRED`, `E_NOT_MUTABLE`                                                                                                                                           |
| Naming `CancellationToken`, or passing an actor without the receive functions a library delivers to                           | `E_UNDEFINED_TYPE`, `E_ACTOR_REQUIRED`, `E_SERVICE_HANDLER`                                                                                                                   |
| Unreadable or invalid package manifest                                                                                        | `E_PACKAGE_MANIFEST`                                                                                                                                                          |
| Choosing a collection or stream element type, comparing elements or implicitly releasing a linear key or set element          | `E_COLLECTION_ELEMENT`, `E_ELEMENT_EQUALITY`, `E_OWN_ELEMENT_RELEASE`                                                                                                         |
| Copying elements, including spreads and array repeats                                                                         | `E_ELEMENT_NO_COPY`                                                                                                                                                           |
| Sharing an unsupported payload or leaving a handle or stream element type unresolved                                          | `E_RC_PAYLOAD`, `E_TYPE_ANNOTATION_NEEDED`                                                                                                                                    |
| Indexing, slicing or changing a read-only place                                                                               | `E_NOT_INDEXABLE`, `E_MISSING_ASSOC_TYPE_BINDING`, `E_NOT_MUTABLE`                                                                                                            |
| Using an open range outside a slice or a non-positive step                                                                    | `E_OPEN_RANGE`, `E_INVALID_STDLIB_ARG`                                                                                                                                        |
| Matching or constructing a variant, destructuring a record or tuple, or comparing value identity                              | `E_PATH_KIND_MISMATCH`, `E_DESTRUCTURE_PATTERN`, `E_IS_VALUE_TYPE`                                                                                                            |
| Passing the wrong source to `Vec.from`, updating from a different record type or using a required binding without an `Option` | `E_TYPE_MISMATCH`                                                                                                                                                             |
| Reading or constructing timestamp fields                                                                                      | `E_TIMESTAMP_FIELDS`                                                                                                                                                          |
| Numeric values outside their type's range, unresolved widths or spreads in byte buffers and arrays                            | `E_LITERAL_OUT_OF_RANGE`, `E_TYPE_ANNOTATION_NEEDED`, `E_LITERAL_SPREAD`                                                                                                      |

### Native, ABI and wire changes

**`hew_types::error::TypeErrorKind` has new variants in place of
`InvalidOperation`.** A Rust client that matches it exhaustively must handle:

`ActorRequired`, `AttributeArgument`, `BlockingOnSignature`,
`CallableTypeArguments`, `CoalesceKey`, `CollectionElement`, `CompletionCycle`,
`DeliveryArguments`, `DeliveryFields`, `DestructurePattern`,
`DirectCallRequired`, `DropImpl`, `DuplicateHook`, `DynBound`,
`ElementEquality`, `EverySignature`, `ExternAbi`, `ForkOperand`,
`HookSignature`, `HostExport`, `InterceptSignature`, `LinkPartition`,
`LiteralOutOfRange`, `LiteralSpread`, `MacroPrivateReference`,
`MacroUnboundName`, `MailboxReply`, `MessageRecovery`, `NestedResult`,
`OffloadSignature`, `OpenRange`, `OptionPropagation`, `PackageManifest`,
`RcPayload`, `RecursiveAlias`, `RequestTarget`, `RetiredActorBuiltin`,
`SelectArm`, `SelectBorrow`, `ServiceHandler`, `ServiceInterface`,
`ServiceWire`, `SpawnTarget`, `TaskEscape`, `TimestampFields`, `WhereSubject`,
`WireVariantTag`.

These variants carry codes that existed before, but only inside the message:

| Variant                     | Code                             |
| --------------------------- | -------------------------------- |
| `ActorFieldConditionalInit` | `E_ACTOR_FIELD_CONDITIONAL_INIT` |
| `ActorFieldDeferred`        | `E_ACTOR_FIELD_DEFERRED`         |
| `ActorFieldUninitialized`   | `E_ACTOR_FIELD_UNINITIALIZED`    |
| `DynSlotSuspends`           | `E_DYN_SLOT_SUSPENDS`            |
| `ElementNoCopy`             | `E_ELEMENT_NO_COPY`              |
| `EmbedDecode`               | `E_EMBED_DECODE`                 |
| `EmbedFormat`               | `E_EMBED_FORMAT`                 |
| `EmbedKey`                  | `E_EMBED_KEY`                    |
| `EmbedNeedsType`            | `E_EMBED_NEEDS_TYPE`             |
| `EmbedType`                 | `E_EMBED_TYPE`                   |
| `GenericHandler`            | `E_GENERIC_HANDLER`              |
| `IncludeNotFound`           | `E_INCLUDE_NOT_FOUND`            |
| `IncludeOutsidePackage`     | `E_INCLUDE_OUTSIDE_PACKAGE`      |
| `IsValueType`               | `E_IS_VALUE_TYPE`                |
| `LambdaSelfEscape`          | `E_LAMBDA_SELF_ESCAPE`           |
| `LinearElementRelease`      | `E_OWN_ELEMENT_RELEASE`          |
| `MacroArguments`            | `E_MACRO_ARGUMENTS`              |
| `OptionalChainMutates`      | `E_OPTIONAL_CHAIN_MUTATES`       |
| `OptionalChainNotOption`    | `E_OPTIONAL_CHAIN_NOT_OPTION`    |
| `OptionalChainResult`       | `E_OPTIONAL_CHAIN_RESULT`        |
| `SerialKeyCollision`        | `E_SERIAL_KEY_COLLISION`         |
| `SerialSkip`                | `E_SERIAL_SKIP`                  |
| `SourceLocation`            | `E_SOURCE_LOCATION`              |
| `UnknownMacro`              | `E_UNKNOWN_MACRO`                |

The offload, blocking call and macro codes also come from the kind now. Missing
or inconsistent checker metadata is a compiler fault, reported as
`CheckerInvariant` on the internal channel.
