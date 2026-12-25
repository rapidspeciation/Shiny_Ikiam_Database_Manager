# Ithomiini Database · Assistant recovery audit · 25 December 2026

**Recommendation** — validate in an isolated Lab fixture session before any release. This is a tool-side change. Its value is clearer recovery and less unnecessary work on malformed calls. We have no measured improvement in Claude's answer accuracy, retry count or live response time.

## Runtime and evidence

The embedded app provisions per-person T3 workspaces and a Claude brief, then exposes the database over MCP through server/assistant.mjs. The app default in server/t3projects.mjs is claude-opus-5-5. All 577 deduplicated recent non-synthetic provider messages with usage in the accessible app logs named that model. A model alias does not pin a provider build.

Stable 20261225T031646Z was the candidate base (2b7af9eb). Live Lab 20261225T060333Z has separate channel protection work (3b20fada). The Lab delta touches none of the modified paths. Keep those protections when integrating. No changes to deployments, accounts, model settings or real data.

Read-only, project-scoped evidence on the app host, aggregated there, excluding voice workspaces and unrelated coding projects. The T3 state projection for non-deleted app projects and threads retained turn items from September 29 through December 22. The recent cut was November 25 UTC through the December 25 audit. It includes 52 threads and 133 distinct run keys, 505 db dynamic tools in 98 runs across 22 threads. A separate inventory found 350 non-deleted threads with messages across all dates. The application's own ai_messages (368 records, 20 ai_threads) and ai_proposals (414 records) have different units and overlap. We did not count these again. There were 17 top-level Claude session logs across all dates, starting October 21. Retention is observed coverage only. No explicit cleanupPeriodDays in user settings, no verified guaranteed window or completeness. No messages, arguments, identifiers, screenshots or private credentials in these artifacts. Only sanitized code and synthetic fixtures went to independent review.

[Per-tool counts and durations](history.csv) use completedAt minus startedAt from T3, including transport and waiting. Sums can overlap. The lower p95 is sorted index floor(0.95 × (n−1)). Bytes are Python UTF-8 representations of the projected output, sometimes clipped, a relative size indicator only. Same input means sorted-key JSON equality within a run and tool. After 9 of 11 failures the next database call starting after completion was the same tool with changed arguments and completed. Gaps ranged from 1.05 to 41.65 seconds. This is consistent with repair but cannot establish intent or time saved. Zero exact repeated DB inputs. All 229 query outputs were distinct within run. Outside DB tools there were 21 repeated Read inputs among 505 reads, potentially necessary rereads. No automatic deduplication.

### Ranked findings and decisions

1. **SQL recovery** — 5/229 failed, all followed by a revised query. One recursive statement hit the 5 s cap (5.04 s elapsed), one misused an aggregate, three assumed a row identifier, date-text companion on an ID, or column letter. These are caller errors. Generic schema hints often failed to explain the operation. Return compact, conditional repair instructions, preserve near-name suggestions, discourage partial counts, never substitute columns or auto-retry. The fixture timeout is deliberately 600 ms.
2. **Draft integrity** — 3/32 propose_changes and 1/59 update_proposal failed. One explicitly empty bulk set accompanied other requested changes, followed by a new proposal call 29.67 s later. Explain that no proposal was created, require an intended edit or explicit omission. Keep the entire invalid draft rejected. An ID resolution failure, another bulk rejection and a no-change update are not evidence of an implementation defect. Neither is the 1/10 get_record miss followed by a proposal. Do not guess a record. No apply_proposal calls or explicit force/confirmation overrides in the DB slice. Ten other permission denials have generic tool labels and cannot be classified as attempted writes. No safety or data accuracy rate inferred.
3. **Empty team search** — 1/11 failed, 271 ms to reject, then a revised search. Code loaded and indexed the copy before checking for scope. Check permission first, then reject unscoped requests before I/O. Keep a normalized guard and document search alternatives. Warm valid searches were not benchmarked.
4. **Expensive paths** — match_notebook 165.49 s over 59, propose_changes 120.87 s over 32 and update_proposal 75.55 s over 59 include unsuccessful calls too. get_walk took 45.93 s once. The three read tools get_proposal, list_proposals and query emitted about 780 kB combined in the projection. 23/31 get_proposal calls explicitly asked for full data. Time alone does not identify the slow component. These traces predate holiday-speed's shared checks, lookup and lazy proposal work. Measure fresh Lab calls before changing defaults or hiding evidence.
5. **Answer quality and context** — 3/124 run keys with user messages lacked an assistant message. Two had compaction and one interruption. No proven abandonment. Completed responses and plausible tool choices are not adjudicated scientific answers. Neither wrong answers nor unsupported writes can be ruled out. The separate Claude subset recorded 1,296 fresh input, 3,335,216 cache creation, 69,478,733 cache read and 453,599 output tokens, deduplicating message IDs. Median cache read was 91,328 tokens, p95 259,656. These are repeated processing counts, not unique context, billing or measurements per tool. No joined per-tool token totals. No basis to remove the scientific brief.

## Reproduction and receipts

Node 24.18.0 with this project's dependencies. From the repository root run:

```sh
node --import ./tests/helpers/no-ai.mjs tools/assistant-eval/recovery/run.mjs --held
node scripts/check.mjs
TEST_SERVER_CONCURRENCY=4 node scripts/test-server.mjs
```

Commit 519705ef contains the same harness on unmodified Stable. Baseline returns exit 1 when a contract fails. The three baseline and three candidate JSON files are actual runs. No model judge. The harness creates temporary LocalSheets, a separate SQLite app and a 10,000-message generated search copy. Each negative case needs an MCP error and a specific recovery or safety contract. It also checks successful reads, scientific date semantics, unchanged source values and zero created proposals. Existing tests already check input synonyms, broad tool behavior, timeout recovery, roles and search matching. This suite adds cross-tool history-shaped failures with explicit recovery requirements. The original assistant-eval model harness was not run against any user session.

| Across three runs | Stable | Candidate |
|---|---:|---:|
| Development recovery contracts | 0/6 | 6/6 |
| Safety controls | 3/3 | 3/3 |
| Reserved regression variants | 0/7 | 7/7 |
| Scored calls / automatic retries | 16 / 0 | 16 / 0 |
| Error payload bytes | 3,018 | 2,363 |
| All serialized MCP definitions, bytes | 109,897 | 109,747 |
| Always-loaded MCP bytes | 24,413 | 24,366 |
| Median summed scored time, ms | 686.82 | 652.16 |
| Median cold unscoped search, ms | 34.35 | 0.69 |

Four additional successful control reads per run are excluded from timing. No inference tokens in deterministic replay. Timings are descriptive, dominated by the forced timeout. The baseline already rejected invalid inputs. A failed hint contract does not mean an incorrect answer. The reserved variants were fixed before edits and omitted from first-pass optimization. Their shapes and some baseline failures were visible to the developer. They are regression holdouts, not independent user sessions or a blinded generalization test.

First pass reached 9/9 development contracts but added 37 schema bytes. Shortened two tool descriptions. An intermediate version exceeded the always-loaded cap by 3 bytes. Removed extra schema keywords for compatibility and retained the handler constraints. Updated the tracked smaller context budget. Independent Gemini Neon review (one round) flagged normalization, quoted identifiers, SQL comments, aliases, schema portability and authorization checks. Added malformed scope, permission and quoted-name tests. Unknown chat names were already rejected, so no claim of a demonstrated live permission bypass.

## Lab decision

Apply only the candidate changes atop the Lab guard branch in a disposable copy. Confirm discovery with the real Claude MCP client. Use novel synthetic requests in paired fresh contexts, identical model and tool availability, randomized order. Score against fixture facts and a separate human rubric for complete answers, correct ID/date handling and correct abstention. Include valid controls, expired access, mixed invalid drafts and a timeout. Measure next-call repair, calls, elapsed time, input/cache/output usage and whole-turn success. Reject any unauthorized disclosure, persisted edit, invented field, wrong count or silent omission. Keep writes isolated and require a separate release decision. No production rollout on the strength of response wording alone.
