### Behaviour changes

- The checker no longer reports `InvalidOperation`. Tools should read the
  diagnostic's own code. The same Hew programs are accepted.

  | Mistake | Diagnostic codes |
  | --- | --- |
  | Constraining the wrong type in a `where` clause | `E_WHERE_SUBJECT` |
  | Invalid or conflicting trait object bounds, ambiguous associated items or unknown type arguments | `E_DYN_BOUND`, `E_ASSOC_ITEM_AMBIGUOUS`, `E_TYPE_ANNOTATION_NEEDED` |
  | Recursive type aliases or associated types | `E_RECURSIVE_ALIAS` |
  | Handwritten implementations of `Drop` or `Machine` | `E_DROP_IMPL`, `E_MACHINE_DECLARATION` |
  | Unsupported foreign ABI or a type with no C representation | `E_EXTERN_ABI` |
  | Invalid C exports, attributes, symbol names or templates | `E_HOST_EXPORT`, `E_ATTRIBUTE_ARGUMENT`, `E_DUPLICATE_DEFINITION`, `E_EXTERN_SYMBOL_TEMPLATE` |
  | Invalid interface declarations, inheritance or parent names | `E_SERVICE_INTERFACE`, `E_DUPLICATE_DEFINITION`, `E_UNDEFINED_TYPE`, `E_AMBIGUOUS_NAME` |
  | Invalid child set member type or assignment target | `E_ACTOR_REQUIRED`, `E_NOT_MUTABLE` |
  | Naming `CancellationToken`, or passing an actor without the receive functions a library delivers to | `E_UNDEFINED_TYPE`, `E_ACTOR_REQUIRED`, `E_SERVICE_HANDLER` |
  | Unreadable or invalid package manifest | `E_PACKAGE_MANIFEST` |

### Native, ABI and wire changes

- Rust clients matching `hew_types::error::TypeErrorKind` exhaustively must
  handle `WhereSubject`, `DynBound`, `RecursiveAlias`, `DropImpl`, `ExternAbi`,
  `HostExport`, `OffloadSignature`, `BlockingOnSignature`, `MacroUnboundName`,
  `MacroPrivateReference` and `PackageManifest`. `InvalidOperation` is gone. The existing offload, blocking
  call, macro and actor field initialization codes now come from the kind
  instead of the message. Inconsistent checker metadata reports
  `CheckerInvariant` on the internal channel.
