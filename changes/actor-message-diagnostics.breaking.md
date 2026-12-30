### Behaviour changes

- Tools that match `InvalidOperation` in checker output should match the
  following codes for actor and message errors. Run `hew explain CODE` for
  the fix. The same programs are accepted.

  | Mistake | Diagnostic codes |
  | --- | --- |
  | Delivery target, options or named arguments | `E_ACTOR_REQUIRED`, `E_DELIVERY_ARGUMENTS`, `E_NAMED_ARG_UNKNOWN`, `E_NAMED_ARG_DUPLICATE`, `E_NAMED_ARG_MISSING` |
  | Calling a method on a lambda actor view | `E_LAMBDA_ACTOR_SEND` for `.send`, `E_UNDEFINED_METHOD` for other names |
  | Message access, recovery or redirection | `E_DELIVERY_FIELDS`, `E_MESSAGE_RECOVERY`, `E_REQUEST_TARGET` |
  | Waiting for a reply or combining queued messages | `E_COMPLETION_CYCLE`, `E_MAILBOX_REPLY`, `E_COALESCE_KEY` |
  | Interceptors, lifecycle hooks and periodic handlers | `E_ARGUMENT_COUNT`, `E_DUPLICATE_HOOK`, `E_INTERCEPT_SIGNATURE`, `E_HOOK_SIGNATURE`, `E_EVERY_SIGNATURE`, `E_ATTRIBUTE_ARGUMENT`, `E_UNKNOWN_ATTRIBUTE`, `E_INVALID_DURATION` |
  | Service types, implementations and wire declarations | `E_ACTOR_REQUIRED`, `E_SERVICE_WIRE`, `E_SERVICE_INTERFACE`, `E_SERVICE_HANDLER`, `E_UNDEFINED_TYPE`, `E_SUPERVISOR_CHILD_NOT_SUPERVISABLE`, `E_WIRE_VARIANT_TAG` |

### Native, ABI and wire changes

- Rust clients matching `hew_types::error::TypeErrorKind` exhaustively must
  handle `ActorRequired`, `DeliveryArguments`, `DeliveryFields`, `MessageRecovery`,
  `RequestTarget`, `CompletionCycle`, `MailboxReply`, `CoalesceKey`, `DuplicateHook`,
  `InterceptSignature`, `HookSignature`, `EverySignature`, `AttributeArgument`,
  `ServiceWire`, `ServiceInterface`, `ServiceHandler` and `WireVariantTag`.
  `ActorFieldUninitialized`, `ActorFieldConditionalInit`, `GenericHandler`,
  `SerialSkip` and `SerialKeyCollision` carry the existing
  `E_ACTOR_FIELD_UNINITIALIZED`, `E_ACTOR_FIELD_CONDITIONAL_INIT`,
  `E_GENERIC_HANDLER`, `E_SERIAL_SKIP` and `E_SERIAL_KEY_COLLISION` codes.
  Read the code from the diagnostic instead of parsing the message.
  `CheckerInvariant` reports a compiler fault on the internal channel.
