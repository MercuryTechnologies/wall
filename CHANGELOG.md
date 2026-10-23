# Changelog

## 0.5.0

- Bricks no longer carry their implementation or an error type
- `deriveRegistry "Name" ['brick]` generates a record which carries the implementation

## 0.4.0

- Naming: layout becomes plan. A plan is the JSON serializable part of a layout.
  A layout additional includes generated dependencies. This allows you to assert
  on layouts in tests, but render plans at lint time.

## 0.3.0

- Breaking: capabilities were fixed to `IO`. The capabilities are now
  polymorphic and choice is deferred to run time.

## 0.2.0

- Breaking: remove `brickRuntimeValidation`. Check dependency outputs in `brickBuild` and return `Left` instead.
- Breaking: remove `ensure` from `MonadWall`. Bind the reference returned by `lay` and pass it to each brick that needs it.

## 0.1.0

- Breaking: `brickUniqueBy` now takes input and dependencies and returns a list of unique keys (`\input dependencies -> [...]`).
- Add `catalogEntryUniques` and `CatalogUnique` to describe each unique key in the catalog.

## 0.0.1

- Initial release.
