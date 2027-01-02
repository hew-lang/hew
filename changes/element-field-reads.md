### Changed

- Reading part of a list, map or array element in a statement that then changes the collection, such as `items[i].count = items[i].count + 1`, no longer copies the whole element.
