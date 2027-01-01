### Behaviour changes

#### Observability

**The `registry.conflicts_total` series is gone.** It always read zero:
registering a name that is already taken points the name at the new actor and
refuses nothing. Remove it from dashboards and alerts.
