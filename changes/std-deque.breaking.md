### Source changes

#### Standard library API

**`std.deque`.** A `Deque<T>` is an ordinary value that holds any type.

| Before                             | Now                                                     |
| ---------------------------------- | ------------------------------------------------------- |
| `let dq = deque.new();`            | `var dq = deque.new();`                                 |
| `deque.Deque`                      | `deque.Deque<i64>`                                      |
| `let item = dq.pop_front();`       | `let item = dq.pop_front().expect("a waiting item");`   |
| `dq.close();`                      | delete                                                  |

### Behaviour changes

- A copy of a `Deque` is independent. A function that takes one and pushes to it
  changes its own copy: return the deque, or keep it in an actor.
- `pop_front` and `pop_back` return `None` on an empty deque. They trapped with
  `IndexOutOfBounds`.

### Native, ABI and wire changes

- The `hew_deque_*` functions are gone.
