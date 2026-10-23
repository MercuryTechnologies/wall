# wall-graphula

graphula on wall: a `GraphulaT` program generates and inserts a graph of
entities, and the committed bricks come out as a replayable `fixtures.wall.json`.

This is a small demo layer on top of [wall](../README.md). Graphs are written
the way graphula writes them; the extra is the plan that comes out of a run.
Because it is plain data, you can lint it, check it into version control, edit
it by hand, and replay it against a fresh database to get the same rows.

```haskell
simpleGraph :: Monad m => GraphulaT s m (Outputs s (Key Enrollment))
simpleGraph = do
  school <- node buildSchool () mempty
  teacher <- node buildTeacher (TeacherReferences (placedReference school)) mempty
  ...
  pure (placedOutput enrollment)
```

- `node` and `nodeKeyed` generate an input with `Arbitrary`, apply the
  `NodeOptions` (`edit`, `constrain`), insert, and retry with a fresh input when
  the insert fails. Pin fields with `edit`, or pass `mempty` to keep the input
  random.
- A program ends in an `Outputs`. `placedOutput` returns the real key of a
  placed entity.
- `runGraphulaT` returns the outputs in `graphulaOutcome`, the plan data in
  `graphulaPlan`, and in `graphulaLayout` a `Layout` that replays the run with
  `runLayout` and returns the same typed values.
- Only committed bricks are recorded.

## Bricks and masons

Each entity has a brick, built from the function that turns its dependencies and
input into a row, and one `deriveRegistry` lists them all:

```haskell
teacherBrick :: Brick TeacherInput TeacherDependencies TeacherId
teacherBrick = nodeBrick buildTeacher

$(deriveRegistry "University" ['schoolBrick, 'schoolKeyedBrick, 'teacherBrick, ...])
```

`entityMasons` fills the masons record from one `EntityCapabilities m`, and
`sqliteEntityCapabilities` supplies them for a `SqlBackend`.

## Session

`WALL_DB` names the sqlite file (default `:memory:`).

```
$ WALL_DB=original.db nix run .#wall-graphula -- generate 101 > fixtures.wall.json
$ nix run .#wall-graphula -- lint fixtures.wall.json
ok
$ WALL_DB=replayed.db nix run .#wall-graphula -- run fixtures.wall.json
ok
$ WALL_DB=original.db nix run .#wall-graphula -- rows > original.json
$ WALL_DB=replayed.db nix run .#wall-graphula -- rows > replayed.json
$ diff original.json replayed.json                             # identical

$ nix run .#wall-graphula -- catalog                           # bricks available to compose
```

Every other `wall` command (`template`, `splice`, `graph`, `mermaid`) works too.
