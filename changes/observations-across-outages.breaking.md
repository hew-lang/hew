### Behaviour changes

#### Runtime

**A remote monitor or link keeps its grant.** A monitor or link made through a
handle from `Node.lookup` used to give its grant back when the handle was
dropped. It now keeps the grant while it lasts, because the peer needs it to
register the observation again after a dropped connection. A program that
watches more than 64 actors of one node without holding their handles can get
`LookupError.AtCapacity`. Raise `HEW_NODE_GRANT_LIMIT` on the node that
publishes them, or close monitors that are no longer needed.
