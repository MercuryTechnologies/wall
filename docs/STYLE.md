# Style Guide

## No list comprehensions

Use `map`, `filter`, folds, or do-notation instead. Pattern guards in equations
and case alternatives are fine.

## Do not shorten words

Examples,

- `capabilities`, not `caps`
- `dependencies`, not `deps`

## No record wildcards

Do not pattern match with `Record {..}`. Field punning is fine.

## Do not split imports into blocks

Keep all imports in a single contiguous block.
