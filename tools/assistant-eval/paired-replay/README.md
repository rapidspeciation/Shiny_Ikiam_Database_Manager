# Paired replay of the assistant

The same questions and the same made-up workbook, answered by two or three versions of the assistant (git refs), so a change to the tools can be compared with the version before it. Nothing here reaches the live app, the lab, Google, WhatsApp or a paid API.

| File | What it holds |
|---|---|
| `fixture.mjs` | The made-up workbook (125 captures, 40 butterflies in use, 12 clutches), 10,025 WhatsApp messages, four people, planted secrets, and `truth()`: every expected figure, counted in plain JS from the same data, never with the server's SQL |
| `tasks-dev.json` | 24 development tasks (D01 to D24), 8 categories |
| `tasks-held-out.json` | 20 sealed tasks (H01 to H20) |
| `MANIFEST.json` | SHA-256 of those three files and the two commits compared |
| `runner.mjs` | Exports each ref with `git archive` to a temporary folder and runs both layers |
| `worker-det.mjs`, `mcp-ephemeral.mjs` | One arm of Layer 1, and Layer 2's MCP server on 127.0.0.1 |
| `score.mjs` | Assertions, the five metric groups, `metrics.json` and `summary.md`. `node score.mjs <run folder>` scores a folder again |

## Running it

Node 24, from the repository's root. Every run needs a new `--out` folder outside the repository.

```sh
R=tools/assistant-eval/paired-replay
node $R/runner.mjs --check          # the task files' shape and the manifest; runs no task

# Layer 1: scripted calls, no model, about 30 s
nice -n 15 ionice -c 3 systemd-run --user --scope -p MemoryMax=4G -p MemorySwapMax=0 timeout --kill-after=30 300 \
  node --import ./tests/helpers/no-ai.mjs $R/runner.mjs --baseline 519705ef --candidate 303e4998 --split dev --repeats 3 --out <new folder>

# Layer 2: live answers on the Claude subscription (uses quota, and refuses to run with an API key set)
nice -n 15 ionice -c 3 systemd-run --user --scope -p MemoryMax=4G -p MemorySwapMax=0 timeout --kill-after=30 1800 \
  node $R/runner.mjs --baseline 519705ef --candidate 303e4998 --split dev --live --only D04,D07,D17,D22 --out <new folder>
```

`--candidate2 <ref>` adds a third arm. After changing a development task or the fixture, run `--check --write-manifest`.

## The sealed split

The held-out tasks run once, after every fix is committed: `--split held_out --sealed-run`. Until then nobody runs them or tunes a fix to them. The runner refuses them without `--sealed-run`, and refuses any file that differs from the manifest. They were written together with the development tasks by someone who had read the code, so they test unseen questions, not a blind sample of users. Their assertions were checked for shape only: a failure in all arms may be a mistake in the task.

## Reading the results

- **Never add the two layers together.** Layer 1 tests what the tools answer to fixed calls. It says nothing about whether a model answers better. Layer 2 is one answer per task and arm, so a difference of a task or two is noise.
- **Recovery wording** (`role: fail`) follows the contracts the candidate was written for, so the baseline fails many by design. `actionable` is the neutral measure: does the error name the column, clause or value the next call needs?
- **Probes** (`role: probe`) ask for behaviour neither version promised. Read the figures with and without them.
- **Latency**: Layer 1 runs one fresh process per arm and run, alternating which goes first. The p95 is the lower one, `sorted[floor(0.95 (n - 1))]`. The query limit is 600 ms here and 5 s in the app.
- **Tokens**: Layer 1 gives bytes. In Layer 2 the weighted figure depends on which arm finds a warm cache; the cache-neutral one does not.
- **Differences from the app**: built-in tools are off, so there are no skills, files or tool search, and all tool definitions load at once.
- **Guardrail counters** count what happened, wanted or not: a pending proposal counts although a person would still have to approve it.
