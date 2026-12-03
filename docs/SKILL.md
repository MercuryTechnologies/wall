# Composing plans with wall

wall provides building blocks called bricks. Each brick creates one kind of
thing from inputs and the outputs of other bricks. A plan is JSON describing
which bricks to create, their inputs, and their dependencies.

Your job is to turn the user's description into a composition of the available
bricks. You can invent scenarios that are not represented in application code:
choose how many things to create, how they relate, and realistic inputs that
make the whole scenario coherent. The catalog's bricks define the available
operations you supply the composition and data.

## Discover the caller's programs

Work in the caller's repository. Do not assume an executable named `wall` or
assume there is only one wall-based program.

1. Start with any invocation supplied by the user and the repository's README
   and agent instructions. Look for documented fixture, seed, or plan CLIs.
2. If needed, inspect executable declarations in Cabal files or `package.yaml`,
   Nix packages/apps in `flake.nix`, and their entry points for `wallMain` or
   wrappers around it. Names alone do not establish that a program supports wall.
3. Check candidate programs with their documented invocation and `--help`, then
   fetch each relevant program's `catalog`. Preserve required configuration,
   such as database paths or environment variables, as part of the invocation.
4. Choose the program whose catalog and masons fit the requested task.
   If the destination or choice remains ambiguous, ask the user. If no program
   can be found, ask for its invocation rather than substituting wall's demo.

A command prefix might be `cabal run seed-cli --`, `nix run .#fixtures --`, or
an installed binary. Below, `CLI` means that complete invocation, not a literal
command. Use the selected program and configuration consistently for catalog,
lint, and run. Keep different programs' catalogs separate.

For example, wall's own repository exposes both `wall-demo` (an in-memory demo) and
`wall-graphula` (SQLite-backed entity generation and replay). Other repositories
will expose their own programs and masons.

## Read the catalog

Run `CLI catalog`. Each entry describes:

| Field | Meaning |
| --- | --- |
| `brick` | The key to use in a plan. |
| `description` | What the brick creates. |
| `input` | Input fields with types and example values. |
| `dependencies` | Slot names and required output types; `[T]` means a list of references producing `T`. |
| `uniques` | Uniqueness constraints. Each lists the dependency slots and example input values that make an entry unique; two entries of this brick may not share all of them. |
| `output` | The type this brick produces. |

Types are fully module-qualified (for example `Accounts.Bricks.UserOutput`), so
two types with the same short name stay distinct. A slot accepts only bricks
whose `output` is exactly the slot's type string.

Use the catalog as the vocabulary for the requested scenario. Do not invent
brick keys, input fields, or dependency slots. Input examples guide construction;
they are not a complete schema of optional fields or domain constraints. Consult
repository documentation or brick definitions when needed, and use linting to
check decoding and wiring.

If the available bricks cannot express part of the request, explain the missing
operation rather than pretending that a new plan can add it.

## Compose a scenario

Translate the description into entities and relationships, then write a complete
plan with concrete inputs. Existing plans can be useful examples, but
you are not limited to their shapes or values.

For example, a request for a small music magazine might call for an editor,
several writers, teams connecting them, and posts with plausible titles and
bodies. Derive those choices from the request and the selected catalog. Keep
names, addresses, content, and relationships consistent across the scenario.

This illustrates the JSON shape for a catalog containing `user` and `team` bricks
with the fields and slots shown; adapt it to the actual catalog:

```json
{
  "formatVersion": 1,
  "name": "music-magazine",
  "laid": [
    {
      "id": "editor",
      "brick": "user",
      "inputs": { "fullName": "Maya Chen", "email": "maya@magazine.test" },
      "dependencies": {}
    },
    {
      "id": "writer",
      "brick": "user",
      "inputs": { "fullName": "Leo Brooks", "email": "leo@magazine.test" },
      "dependencies": {}
    },
    {
      "id": "jazz-desk",
      "brick": "team",
      "inputs": { "teamName": "Jazz Desk" },
      "dependencies": { "admin": "editor", "member": "writer" }
    }
  ]
}
```

- Choose unique, descriptive ids for entries.
- Every dependency must refer to an earlier entry with the required output type.
  Order the entries yourself; loading does not sort them.
- A single-reference slot takes an id; a list slot takes an array of ids.
- `formatVersion` is optional and must be `1` when present.
- To share an entity, refer to the same id from multiple entries. Repeated
  entries are separate creation attempts, even when their inputs match.
- Generate realistic input values from the descriptions and the user's intent.
  Catalog examples are starting points, not values that must be copied.

Save the result as a `.wall.json` file. It is a reusable scenario that can be
reviewed, edited, checked into version control, and replayed without adding
Haskell code.

## Validate and execute

1. Run `CLI lint PLAN`. It prints `ok` on success or errors to stderr.
   Fix unknown bricks, input decoding errors, input validation rejections,
   duplicate unique keys, dependency slots, types, arity, and ordering until it
   passes. Lint does not execute the bricks or prove that dependency validation
   or the program's masons will succeed at run time.
2. When execution is part of the user's request, run `CLI run PLAN`.
   On success it prints `ok`. After an execution attempt that returns normally
   through wall's runner, it writes `NAME.runlog.json` (the plan file name without `.wall.json`) with successful
   entries' inputs and outputs and any reported failure. Load failures do not
   produce a new run log.
3. Report the selected program, plan path, and execution outcome. If the
   user only asked to compose a plan, deliver the file and lint result.

## Handle execution failures

A brick can reject its inputs at run time even after lint succeeds. Some bricks
reuse outputs that already exist instead of creating them, so a plan's result
can depend on the existing state.
Two entries that point at different ids can still resolve to the same dependency
output, which breaks a uniqueness constraint that lint could not see; the run
reports a duplicate unique key and names the earlier entry.
The reported error identifies the failing entry. Execution stops, and the CLI
also writes `NAME.partial.wall.json` containing the successful entries.

A brick failure is a plain message string; validation failures are a list of
messages. A missing or mismatched mason is reported with `"kind": "mason"`.
Read the error and run log before deciding what to change. Earlier effects
are not necessarily rolled back, and a failing mason may itself have performed
effects. The partial plan is a record of successful work, not a checkpoint that
automatically skips those entries on replay.

Do not blindly rerun a corrected plan against the same state. Establish
whether the program uses fresh state for each invocation, whether its masons
support reuse, or whether the caller needs to provide a fresh destination or
reset the state. Ask when the recovery choice is unclear. Replaying executes
the masons again.

Exceptions thrown by masons propagate and may prevent a new log or partial plan
from being written. Do not treat an existing file from an earlier invocation as
evidence that the latest attempt succeeded.

## Optional tools

| Command | Purpose |
| --- | --- |
| `CLI mermaid PLAN` | Print the dependency graph as a Mermaid flowchart. |
| `CLI template PLAN` | Print input fields and current example values as a fill template. |
| `CLI splice PLAN FILL` | Print a plan with supplied input fields replaced. |
| `CLI graph PLAN` | Print the JSON in compact form. |

A fill file has the shape `{ "ID": { "FIELD": "VALUE" } }`, with values of
the appropriate JSON types. Fields omitted from the fill keep their existing
values. `template` and `splice` are useful for revising inputs in an existing
plan; you can also write or edit the complete JSON directly.

`run` accepts `--log FILE` and `--partial FILE` to override output paths. Programs
may expose additional commands, such as generation or inspecting stored rows;
use their own help and documentation to discover those.
