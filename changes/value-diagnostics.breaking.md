### Behaviour changes

- Tools that match `InvalidOperation` in checker output should use the codes
  below. The same programs are accepted. Read the diagnostic's code directly
  instead of looking for a code at the start of its message.

  | Mistake | Diagnostic codes |
  | --- | --- |
  | Choosing a collection or stream element type, comparing elements or implicitly releasing a linear key or set element | `E_COLLECTION_ELEMENT`, `E_ELEMENT_EQUALITY`, `E_OWN_ELEMENT_RELEASE` |
  | Copying elements, including spreads and array repeats | `E_ELEMENT_NO_COPY` |
  | Sharing an unsupported payload or leaving a handle or stream element type unresolved | `E_RC_PAYLOAD`, `E_TYPE_ANNOTATION_NEEDED` |
  | Indexing, slicing or changing a read-only place | `E_NOT_INDEXABLE`, `E_MISSING_ASSOC_TYPE_BINDING`, `E_NOT_MUTABLE` |
  | Using an open range outside a slice or a non-positive step | `E_OPEN_RANGE`, `E_INVALID_STDLIB_ARG` |
  | Matching or constructing a variant, destructuring a record or tuple, or comparing value identity | `E_PATH_KIND_MISMATCH`, `E_DESTRUCTURE_PATTERN`, `E_IS_VALUE_TYPE` |
  | Passing the wrong source to `Vec.from`, updating from a different record type or using a required binding without an `Option` | `E_TYPE_MISMATCH` |
  | Reading or constructing timestamp fields | `E_TIMESTAMP_FIELDS` |
  | Numeric values outside their type's range, unresolved widths or spreads in byte buffers and arrays | `E_LITERAL_OUT_OF_RANGE`, `E_TYPE_ANNOTATION_NEEDED`, `E_LITERAL_SPREAD` |

### Native, ABI and wire changes

- Rust clients matching `hew_types::error::TypeErrorKind` exhaustively must
  handle `CollectionElement`, `ElementEquality`, `RcPayload`, `OpenRange`,
  `DestructurePattern`, `TimestampFields`, `LiteralOutOfRange` and `LiteralSpread`.
  `ElementNoCopy`, `LinearElementRelease` and `IsValueType` carry the existing
  `E_ELEMENT_NO_COPY`, `E_OWN_ELEMENT_RELEASE` and `E_IS_VALUE_TYPE` codes.
  Inconsistent checker metadata reports `CheckerInvariant` on the internal channel.
