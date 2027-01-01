### Changed

- Dropping a closure whose captures have no custom `close` or nested callables runs directly without the release walker, cutting environment teardown cost by roughly 80%.
