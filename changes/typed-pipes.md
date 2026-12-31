### Changed

- Programs that pass values through typed pipes now take a ready item or write into available buffer space without creating a wait operation, nearly doubling the speed of multi-stage pipe pipelines.
