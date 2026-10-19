# wall

> All in all, it was all just bricks in the wall

- Pink Floyd

wall is a Haskell library for describing how the things your system needs
(users, teams, posts, ...) get created, and in what order. Use it to build
fixtures in a test, seed an application, or expose your own plan-running CLI.

- A **brick** describes how to create one kind of thing from inputs and the
  outputs of other bricks.
- **Capabilities** supply the effects: database writes, API calls, or updates
  to an `IORef` in a test. You can use the same bricks with different capabilities.
  They are supplied when a plan runs, not when bricks are registered.
- A **plan** is plain data describing which bricks to create, their inputs, and
  their dependencies. Supply one as JSON, or build one in Haskell.
- A **layout** is a plan built in Haskell plus a description of which brick
  outputs to hand back to your code after the run.
- A **registry** connects brick names to their definitions and to the part of your
  capabilities record each brick uses. The runner uses it to load and execute a plan.

Building a layout or plan does not execute it. You choose when to run it and which
capabilities to give it. `wallMain` optionally exposes a registry as a CLI.

## Using the library

This example creates a user and a greeting for that user, with all effects
stored in memory. It can run inside a test without a CLI or any files.

### Define your bricks

Save the following as `app/Example.hs`. The examples in this section belong
to the same module.

```haskell
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

module Example where

import Control.Monad (unless)
import Data.Aeson (FromJSON, ToJSON, toJSON)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (find)
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)
import Wall.TH

data UserInput = UserInput { fullName :: Text, email :: Text }
  deriving (Eq, Show, Generic)

-- You could use template haskell instead of Generic here
instance FromJSON UserInput
instance ToJSON UserInput

newtype UserOutput = UserOutput { userEmail :: Text }
  deriving (Generic)

instance ToJSON UserOutput

data UserCapabilities m = UserCapabilities
  { findUser :: UserInput -> m (Maybe UserOutput)
  , createUser :: UserInput -> m (Either Text UserOutput)
  }

user :: Brick UserInput () Text UserCapabilities UserOutput
user = Brick
  { brickKey = BrickKey "user"
  , brickDescription = "Create a user, or reuse an identical one"
  , brickInputValidation = \input ->
      check (T.isInfixOf "@" (email input)) "Invalid email"
  , brickUniqueBy = \input () -> [onInput (email input)]
  , brickBuild = \capabilities input () ->
      findUser capabilities input >>= \case
        Just existing -> pure (Right existing)
        Nothing -> createUser capabilities input
  }

newtype GreetingInput = GreetingInput { text :: Text }
  deriving (Generic)

instance FromJSON GreetingInput
instance ToJSON GreetingInput

data GreetingDependencies = GreetingDependencies
  { greetingDependenciesUser :: UserOutput
  }

-- See the FAQ below if you don't want to use template haskell.
-- This enables us to write layouts in regular `do` syntax.
$(deriveDependencies ''GreetingDependencies)

newtype GreetingCapabilities m = GreetingCapabilities
  { createGreeting :: GreetingInput -> UserOutput -> m (Either Text Text)
  }

greeting :: Brick GreetingInput GreetingDependencies Text GreetingCapabilities Text
greeting = Brick
  { brickKey = BrickKey "greeting"
  , brickDescription = "Greet a user"
  , brickInputValidation = \input -> check (text input /= "") "Empty greeting"
  , brickUniqueBy = \_ _ -> []
  , brickBuild = \capabilities input dependencies ->
      createGreeting capabilities input (greetingDependenciesUser dependencies)
  }
```

`Brick input dependencies error capabilities output` keeps the domain types
explicit. Here errors are `Text`; your application can use its own error type.
Registered inputs need `FromJSON` and `ToJSON` instances, and outputs and errors
need `ToJSON` instances.

`deriveDependencies` generates the `HasDependencies` instance, including its
`PositionalReference`: the references `lay` expects for the brick's
dependencies, in field order. It derives the slot name `user` from
`greetingDependenciesUser`. One dependency takes a bare `BrickReference`, several take a
tuple, and a brick without dependencies uses `()` for both the dependencies and
the reference. List-valued dependency fields take a list of references.

### Compose a layout

Continue `app/Example.hs` with:

```haskell
helloLayout :: Layout UserOutput
helloLayout = layoutOf "hello" $ do
  syd <- lay user (UserInput "Syd Barrett" "syd@pinkfloyd.test") () -- no dependencies
  _ <- lay greeting (GreetingInput "Hello") syd
  pure (output syd)
```

`lay` returns a typed `BrickReference`, not the created user. Passing that reference
as the greeting's dependency connects the two bricks. The runner supplies the
actual `UserOutput` when it executes the greeting.

The block ends with an `Outputs` value saying what to hand back after the run.
`output syd` returns the created user's `UserOutput`; `noOutput` returns `()`.
Combine several with ordinary applicative code, such as
`(,) <$> output syd <*> output other`. The plan inside is `layoutPlan helloLayout`.

You can extract shared compositions into functions returning `Wall (BrickReference a)`
and combine them with `do` notation before calling `layoutOf`. To use one entry in
several places, bind the reference `lay` returns and pass it on:

```haskell
greetTwice :: BrickReference UserOutput -> Wall ()
greetTwice someone = do
  _ <- lay greeting (GreetingInput "Hello") someone
  _ <- lay greeting (GreetingInput "Welcome back") someone
  pure ()
```

### Supply capabilities and run

Finish `app/Example.hs` with:

```haskell
data ExampleCapabilities m = ExampleCapabilities
  { exampleUsers :: UserCapabilities m
  , exampleGreetings :: GreetingCapabilities m
  }

registry :: BrickRegistry ExampleCapabilities
registry =
  registerBrick greeting exampleGreetings (GreetingInput "Hello")
    $ registerBrick user exampleUsers (UserInput "Syd Barrett" "syd@pinkfloyd.test")
    $ emptyBricks

capabilitiesFor :: IORef [UserInput] -> IORef [Text] -> ExampleCapabilities IO
capabilitiesFor users greetings =
  ExampleCapabilities
    { exampleUsers = UserCapabilities
        { findUser = \input -> do
            existing <- readIORef users
            pure (UserOutput (email input) <$ find (== input) existing)
        , createUser = \input -> do
            existing <- readIORef users
            if any ((== email input) . email) existing
              then pure (Left "Email taken")
              else do
                modifyIORef' users (++ [input])
                pure (Right (UserOutput (email input)))
        }
    , exampleGreetings = GreetingCapabilities $ \input output -> do
        let message = text input <> ", " <> userEmail output
        modifyIORef' greetings (++ [message])
        pure (Right message)
    }

runExample :: IO ()
runExample = do
  users <- newIORef []
  greetings <- newIORef []
  result <- runLayout registry (capabilitiesFor users greetings) helloLayout
  case result of
    Left (RunBricksFailed report) ->
      fail (maybe "run failed" (T.unpack . describeRunError) (runLogFailure (reportLog report)))
    Left failure -> fail (show failure)
    Right (created, _report) -> do
      actualUsers <- readIORef users
      actualGreetings <- readIORef greetings
      unless (userEmail created == "syd@pinkfloyd.test")
        (fail "Unexpected created user")
      unless (actualUsers == [UserInput "Syd Barrett" "syd@pinkfloyd.test"])
        (fail "Unexpected users")
      unless (actualGreetings == ["Hello, syd@pinkfloyd.test"])
        (fail "Unexpected greetings")
```

`registerBrick` takes a brick, a function that picks that brick's capabilities
out of your capabilities record (a field selector works), and an example input
for its catalog entry. That example is documentation for callers, not a default
input or an instruction to create anything. Brick keys must be unique in a registry.

The registry holds no capability values, so you can build it, print its catalog,
or lint a plan without a database connection or any other resource. Capabilities
are supplied to `runLayout` when you run. The `IORef`s belong to the caller, so a
test can allocate fresh state, run a layout, and assert on the results. For a
database-backed run, build the record from your database connection instead.

The record is parameterised by a monad, and `runLayout` works in any `Monad m`,
so the same registry can run in `IO`, in a test monad, or in a pure `State`.
Two bricks that share a capability type can use different fields of the record.
Write capabilities as `MonadIO m => ...` when you want them to run in more than
one monad.

### Capability selectors must be monad-polymorphic

A selector pinned to `IO` does not work, example:

```haskell
exampleUsersIO :: ExampleCapabilities IO -> UserCapabilities IO
exampleUsersIO = exampleUsers

badRegistry =
  registerBrick user exampleUsersIO (UserInput "Syd Barrett" "syd@pinkfloyd.test") emptyBricks
```

GHC rejects it with a confusing error:

```
error: [GHC-25897]
    • Couldn't match type ‘m’ with ‘IO’
      Expected: ExampleCapabilities m -> UserCapabilities m
        Actual: ExampleCapabilities IO -> UserCapabilities IO
      ‘m’ is a rigid type variable bound by
        a type expected by the context:
          Capability ExampleCapabilities UserCapabilities
```

`Capability` is defined as,

```haskell
type Capability env c = forall m. (Monad m) => env m -> c m
```

The choice of `m` must be deferred until run time, see `runLayout`. See
`capabilitiesFor` for the expected pattern.

### Build the example

Create `app/Main.hs`:

```haskell
module Main where

import Example (runExample)

main :: IO ()
main = runExample
```

Add an executable stanza to your project's Cabal file:

```cabal
executable seed-example
  main-is: Main.hs
  hs-source-dirs: app
  other-modules: Example
  build-depends: base, aeson, text, wall
  default-language: Haskell2010
```

Make the `wall` library available to your project. For local development, include
your project and a checkout of wall in `cabal.project`, for example:

```cabal
packages:
  .
  ../wall
```

Then `cabal run seed-example` runs the in-memory example and checks its results.
A test suite can depend on the same packages and call `runExample`, or replace
its checks with assertions from your test framework.

## Reusing existing outputs

Within a plan, share things through dependencies. When several bricks need the
same user, `lay` it once and pass the reference to each of them, as `greetTwice`
does above. Loading rejects two entries that share a unique key, so a duplicate
shows up at lint time rather than as a second user.

Reuse in `brickBuild` is for things that already exist outside the plan: state
left by an earlier run, or data your application created itself. Look for the
thing first, return its output if it is there, and create it otherwise. The
`user` brick above does this, so running the same plan twice against the same
state creates each user once.

The capability decides what counts as "the same", so register a stricter or
looser `findUser` to change how much reuse you get. Register a second brick only
if one program needs both behaviors.

Some things to watch for, which wall cannot check:

- Prefer dependencies. Don't rely on `brickBuild` to connect entries in the
  same plan.
- Reuse by the brick's identity: look up by the same key as `brickUniqueBy`,
  including its dependency parts. A course that is unique per school should not
  reuse a course with the same name from another school.
- Use the input. A brick that reuses regardless of its input turns every entry
  into the same output.
- Be deterministic. Given the same input, dependencies, and existing state, make
  the same decision, so replays behave predictably.
- A brick that only reuses and never creates attaches a plan to things that
  already exist. Replaying that plan somewhere new fails.

## Plans as data

The plan of `helloLayout` above encodes to this JSON. `layoutOf` assigns ids in order:
`b0`, `b1`, and so on.

```json
{
  "name": "hello",
  "roots": ["b0"],
  "laid": [
    {
      "id": "b0",
      "brick": "user",
      "inputs": { "fullName": "Syd Barrett", "email": "syd@pinkfloyd.test" },
      "dependencies": {}
    },
    {
      "id": "b1",
      "brick": "greeting",
      "inputs": { "text": "Hello" },
      "dependencies": { "user": "b0" }
    }
  ]
}
```

Save it as `hello.wall.json` to use it with a CLI. Hand-written plans may
use descriptive ids such as `syd` and `hi`, provided references match. A single
dependency is an id; a list-valued dependency is an array of ids.

Entries must appear after their dependencies. Loading checks this order rather
than sorting the plan for you.

`roots` lists the ids whose outputs a caller wants back. It is optional when
reading and defaults to `[]`. In a Haskell layout the roots come from the
`Outputs`. For a plan that never went through `lay`, name the ids you want with
`root @OutputType "id"` and pass the plan to `runPlan`.

### Loading, validation, and execution

The library exposes these execution paths:

| API | Purpose |
| --- | --- |
| `loadPlan registry plan` | Validate a `Plan` against a registry without running capabilities; return load errors or `[Loaded env]`. |
| `runLoaded environment loaded` | Execute loaded entries; return a `RunOutcome` with successful records and an optional failure. |
| `runPlan registry environment plan outputs` | Load, check the outputs, and execute in one call; return a `RunFailure` or the typed value with a `RunReport`. |
| `runLayout registry environment layout` | `runPlan` for a `Layout t` built in Haskell. |

All execution paths use the same runner. Decode JSON read from a file into a
`Plan` with Aeson's `eitherDecode`. To run a plan only for its effects, use
`runPlan registry environment plan noOutput`.

Loading checks brick names, input decoding, unique ids, roots, duplicate unique keys,
dependency slots, target types, arity, and ordering, and runs each brick's
`brickInputValidation` on its decoded inputs. It does not invoke capabilities.
See "Unique keys" below for the duplicate check.

At execution time, `brickInputValidation` runs again before `brickBuild`. Put
checks that depend only on the input in `brickInputValidation`, as the example
above does. Checks that need dependency outputs belong in `brickBuild`, which
returns `Left` before doing any work.

### Unique keys

`brickUniqueBy` lists the keys that must be unique among entries of one brick.
Return `[]` when there is no constraint. The `user` brick above uses
`[onInput (email input)]`, so two users may not share an email. A course name
that is unique within a school combines two parts with `<>`:

```haskell
brickUniqueBy = \input school -> [onInput (name input) <> onDependency school]
```

Each list element is its own constraint, and `<>` joins parts into one
composite key.

Two entries with the same key are a duplicate, and the check runs twice:

- **Loading** compares dependencies by the id they refer to, so lint reports a
  duplicate before anything runs.
- **The runner** compares the actual outputs, so it also catches different ids
  that resolve to the same output. It fails with a duplicate unique key naming
  the earlier entry.

### Results and failures

`runPlan` and `runLayout` return `Either RunFailure (t, RunReport)`:

- `RunLoadFailed` means the plan did not load and no bricks ran.
- `RunOutputsMismatch` means a root names an unknown id or a brick that produces a
  different type than the `Outputs` expects. It is reported before any brick runs.
- `RunBricksFailed report` means execution was attempted and a brick failed;
  inspect `runLogFailure (reportLog report)`.
- `Right (value, report)` is a successful run, with the values you asked for.

- A run log records each successful brick's id, key, input, and output, plus an
  optional failure. Wall relays a brick error's `ToJSON` encoding verbatim, so
  error types need a self-describing encoding: with `deriveJSON`, set
  `tagSingleConstructors = True`, or a single-constructor error serializes as
  `[]` and identifies nothing.
- Execution stops at the first reported failure. Earlier effects are not rolled
  back, and a failing capability may itself have performed effects.
- On execution failure, `reportPartial` contains a plan of the successful
  entries. It is not a checkpoint that skips work when replayed.
- With `runLoaded`, inspect `runFailure` and `runRecords`; `runCommitted` provides
  successful outputs keyed by brick id.
- Exceptions thrown by capabilities propagate rather than becoming recorded brick
  errors. Return `Left` from a capability to report a domain failure through wall.

The library returns these values without writing files. Replaying a plan
executes its capabilities again; use fresh state or make `brickBuild` reuse
existing outputs (see "Reusing existing outputs").

## Building your own CLI

`wallMain :: BrickRegistry env -> (forall a. (env IO -> IO a) -> IO a) -> IO ()`
exposes your registered bricks as a command line program. The second argument
acquires your capabilities for the duration of a run. Continue the example by creating `app/Cli.hs`:

```haskell
module Main where

import Data.IORef (newIORef)
import Example (capabilitiesFor, registry)
import Wall (wallMain)

main :: IO ()
main =
  wallMain registry $ \use -> do
    users <- newIORef []
    greetings <- newIORef []
    use (capabilitiesFor users greetings)
```

Add another executable stanza:

```cabal
executable seed-cli
  main-is: Cli.hs
  hs-source-dirs: app
  other-modules: Example
  build-depends: base, aeson, text, wall
  default-language: Haskell2010
```

Now you can inspect the catalog and run the JSON above:

```sh
cabal run seed-cli -- catalog
cabal run seed-cli -- lint hello.wall.json
cabal run seed-cli -- run hello.wall.json
```

This example's state lasts only for one invocation. A persistent CLI would open
a database connection or API client inside the function passed to `wallMain`. It
is only called for `run`, so `catalog`, `lint` and the other commands never open
a connection or run migrations.

### Commands

Pass these subcommands to your executable (`cabal run seed-cli --` above):

| Command | What it does |
| --- | --- |
| `catalog` | Print the registered bricks, input examples, module-qualified dependency and output types, and unique keys as JSON. |
| `lint PLAN` | Load and validate a plan against this registry. |
| `run PLAN` | Execute it and write `NAME.runlog.json`. |
| `mermaid PLAN` | Print a dependency flowchart. |
| `template PLAN` | Print an input template. |
| `splice PLAN FILL` | Apply a fill file and print the resulting plan. |
| `graph PLAN` | Print the JSON in compact form. |
| `skill` | Print where to fetch the LLM skill. |

`NAME` is the plan's file name without `.wall.json`, so `hello.wall.json`
writes `hello.runlog.json`. On a reported execution failure, `run` also writes
`hello.partial.wall.json`, holding the bricks that were built, and exits
unsuccessfully. Load failures produce neither a new log nor a partial plan.
Override destinations with `--log FILE` and `--partial FILE` on `run`.

### More than one executable

A repository can expose several wall-based CLIs. Each program chooses its own
registry, capabilities, configuration, and extra commands. Catalogs belong to
those programs; there is no single global wall catalog.

Document each executable's purpose and invocation (`cabal run NAME --`,
`nix run .#NAME --`, or an installed binary). Call its `catalog` command to
discover the bricks it actually supports. A plan can be shared between
programs only when their registered bricks have compatible keys, inputs, and
dependency types; the effects depend on the selected capabilities.

## Examples in this repository

This repository exposes two CLI programs:

| Program | Purpose | Inspect its catalog |
| --- | --- | --- |
| `wall` | In-memory demo with `user`, `team`, `post`, and `band` bricks. | `nix run .#wall -- catalog` |
| `wall-graphula` | Generate entity graphs and replay plans against SQLite. | `nix run .#wall-graphula -- catalog` |

From a checkout, you can also use `cabal run wall --` or
`cabal run wall-graphula --`. The default flake package is the in-memory demo:
`nix run .# -- catalog`. Without a checkout, use
`nix run gitlab:chiroptical/wall -- catalog`.

The demo's dependencies are:

```mermaid
flowchart LR
  user -->|admin, member| team
  user -->|author| post
  team -->|team| post
  user -->|manager, members| band
```

`wall-graphula` shows that wall can also be the foundation for a higher-level
fixture library. It reimplements graphula-style composition on top of bricks:
generate inputs with `Arbitrary`, constrain or override them, insert entities,
and connect their dependencies. Those choices belong to the layer above wall;
the bricks and capabilities provide the underlying building blocks.

The interesting addition is that a generated fixture becomes a plan. The
successful creations are recorded as concrete inputs and dependencies, so you
can inspect the result, check it into version control, edit it, or replay it
against a fresh database without rerunning the random generator. A fixture
created through a Haskell API becomes data that the CLI and other tools can use.

See [wall-graphula](wall-graphula/README.md) for a complete generation and replay
session, including its `generate` and `rows` commands and `WALL_DB` configuration.

For library usage with larger fixtures, see
[`test/Wall/Fixture.hs`](test/Wall/Fixture.hs) and
[`test/Wall/RunnerSpec.hs`](test/Wall/RunnerSpec.hs).

## Using an LLM

You define the building blocks; an LLM can invent new ways to compose them.
It is not limited to scenarios already written in Haskell. By reading
the catalog's brick descriptions, input examples, and dependency types, it can
construct a new plan and supply realistic inputs from a natural-language
description, without adding application code.

For example, with the demo bricks you could ask:

> Create a small music magazine with an editor and three writers. Give each
> writer a team with the editor as admin, and two posts with realistic titles
> and bodies about different music genres.

The catalog provides the vocabulary of users, teams, and posts. The LLM chooses
how many to create, how to connect them, and what names, email addresses, titles,
and bodies fit the scenario. That particular composition need not exist anywhere
in your source code: the plan is the new scenario.

This lets you use the same bricks for hand-written tests, generated fixtures,
and bespoke datasets described in conversation. The resulting JSON can be
reviewed, adjusted, saved, and replayed through the same capabilities as any
other plan. The bricks define the available operations and validation;
the LLM supplies the composition and inputs.

Expose your bricks through a CLI built with `wallMain`, then give the LLM the
program's invocation and purpose. If your repository exposes several programs,
identify their catalogs separately so it can choose the appropriate one.

The workflow is to inspect that program's `catalog`, compose a plan, lint
it, and run it with the same program. Its `skill` command points to
[`docs/SKILL.md`](docs/SKILL.md).

## FAQ

### What if I don't want to use Template Haskell?

`deriveDependencies` only writes a `HasDependencies` instance for you, so you
can write it yourself. For the `GreetingDependencies` record above:

```haskell
instance HasDependencies GreetingDependencies where
  type PositionalReference GreetingDependencies = BrickReference UserOutput

  positionalDependencies reference =
    mkDependenciesUnchecked [("user", bondOne reference)]

  dependencyReferences _ references =
    referenceAt "user" references

  dependencyFields _ =
    [("user", Slot SlotOne (someRep (Proxy @UserOutput)))]

  buildDependencies dependencies =
    GreetingDependencies <$> fieldAt "user" dependencies
```

You still need `TypeFamilies`, but not `TemplateHaskell`. Each member plays
one part:

- `PositionalReference` is what you pass to `lay` for this brick: a bare
  `BrickReference` for one dependency, a tuple for several, `()` for none.
- `positionalDependencies` turns that into named slots. Use `bondOne` for a
  single reference and `bondMany` for a list.
- `dependencyReferences` is the inverse of `positionalDependencies`: it rebuilds
  the references from named slots, using `referenceAt` for a single slot and
  `referencesAt` for a list. Wall uses it to evaluate `brickUniqueBy` when
  linting, running, and building the catalog.
- `dependencyFields` describes each slot's name, arity (`SlotOne` or
  `SlotMany`) and output type. Linting and `catalog` use it.
- `buildDependencies` reads the resolved outputs back into your record, with
  `fieldAt` for a single slot and `fieldsAt` for a list.

With several slots, the reference is a tuple in the same order, and the last
member chains the lookups:

```haskell
instance HasDependencies BandDependencies where
  type PositionalReference BandDependencies =
    (BrickReference UserOutput, [BrickReference UserOutput])

  positionalDependencies (manager, members) =
    mkDependenciesUnchecked
      [("manager", bondOne manager), ("members", bondMany members)]

  dependencyReferences _ references =
    (,) <$> referenceAt "manager" references <*> referencesAt "members" references

  dependencyFields _ =
    [ ("manager", Slot SlotOne (someRep (Proxy @UserOutput)))
    , ("members", Slot SlotMany (someRep (Proxy @UserOutput)))
    ]

  buildDependencies dependencies =
    BandDependencies
      <$> fieldAt "manager" dependencies
      <*> fieldsAt "members" dependencies
```

The slot names, arities and types must agree across the four members, and
the compiler does not check that. A mismatch shows up when you lint or run the
plan. Deriving them avoids that, and it is the reason to prefer
`deriveDependencies` when you can. Writing the instance by hand also lets you
use slot names that are not a prefix-stripped field name, or a dependency type
that is not a record.
