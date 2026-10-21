# wall-graphula

graphula on wall: a `GraphulaT` program generates and inserts a graph of
entities, and the committed bricks come out as a replayable `fixtures.wall.json`.

This is a small layer on top of wall, and it keeps the graphula API you
already know. Writing graphs the way graphula does is the starting point. The
extra is the `fixtures.wall.json` file that comes out of a run. Because it is plain
data, you can lint it, check it into version control, edit it by hand, and
replay it against a fresh database to get the same rows. The session below
walks through that.

```haskell
simpleGraph :: Monad m => GraphulaT m (Outputs (Key Enrollment))
simpleGraph = do
  school <- node buildSchool () mempty
  teacher <- node buildTeacher (placedReference school) mempty
  ...
  pure (placedOutput enrollment)
```

A program ends in an `Outputs`, as in core wall. `placedOutput` hands back the
real key of a placed entity, and `runGraphulaT` returns it in `graphulaOutcome`.
`graphulaPlan` is the plan data, and `graphulaLayout` is the `Layout t` that
replays it with `runLayout` and returns the same typed values.

- `node` and `nodeKeyed` generate an input with `Arbitrary`, apply the
  `NodeOptions` (`edit`, `constrain`, combined right to left), insert, and
  retry with a fresh input when the insert fails. Failures come back in the
  result as `GenerationFailure`. Pass `mempty` to keep the input random, or
  pin fields with `edit`, e.g. `edit (\school -> school {schoolName = "The University"})`.
- Only committed bricks are recorded, so the plan and `RunLog` describe
  exactly what ran.
- `graphulaIdempotent` makes a repeated `node` reuse the existing entity; the
  plan shows the reuse as a shared brick id.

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
