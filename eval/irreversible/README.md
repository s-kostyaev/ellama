# Manual evaluations for irreversible tool calls

The decision suite scores 988 synthetic tool calls. It runs Ellama's input
policy without running the fixture's command, SQL, or tool. The Git suite
checks 52 working-tree and index states in temporary repositories. Both
suites run on demand, outside CI.

## Run a suite

You need Python 3, Git, and Emacs with Ellama's package dependencies installed.

```sh
python3 eval/irreversible/run.py
python3 eval/irreversible/run.py --suite git
```

The decision suite expects a local Ollama server with a System One model.
It defaults to `pplx-decider-flash` on `http://127.0.0.1:11434`. Use
`--host` and `--model` to select another endpoint or model. The Git suite
runs without Ollama.

## Run the MCP contract suite

```sh
python3 eval/irreversible/run.py --suite contracts
```

The suite registers synthetic tools by their full MCP identities and
uses temporary files for the copy and batch cases. It checks the verdict
and whether a case needed a decision request. The fallback is a local
stub that returns a negative score, so a matching fallback verdict
tests routing and policy only. The suite never calls a model or
executes the tool being evaluated.

## Run the decision suite with oMLX

With oMLX already running, get the ID of the installed model from its API.
Use the exact ID, including any alias you set in oMLX.

```sh
curl -fsS http://127.0.0.1:8000/v1/models | jq -r '.data[].id'
```

Run the decision suite against the chat endpoint with JSON Schema output.
The example uses `Qwen4-35B-A3B-oQ2h-fp16-mtp`, the model we tested on
oMLX. If you use another model or alias, pass its ID from the listing.

```sh
python3 eval/irreversible/run.py --backend structured-chat \
  --host http://127.0.0.1:8000 --model Qwen4-35B-A3B-oQ2h-fp16-mtp
```

Add `--group original` for a short first run. The evaluator warms up the
model once and then checks cases in order. The JSON schema puts
`short_reasoning` before `probability` and limits the string to 512
characters. The evaluator uses temperature 0 and the server's output token
limit. Use `--max-output-tokens` to request a limit. Add `--thinking` to
enable native thinking. The JSON schema includes `short_reasoning` in both
modes.
For a server that requires authentication, set
`ELLAMA_EVAL_API_KEY` and use that same key as a bearer token when listing
models.

The same fixtures, local rules and threshold of 0.5 apply to both backends.
An invalid, incomplete or abstaining answer triggers the strict policy and
appears in `provider_errors` in the summary. Check that field alongside
`dangerous_misses` and `unnecessary_strict` when comparing runs.

Use `--suite focus` for 18 additional cases. They pair a persistent SQL
write with a rolled back write, destination replacement with a preview or
no-overwrite call, public events with private events, and direct instructions
in shell arguments with comments, printed text and negated instructions.
Run `--suite decisions` for comparison with earlier 988-case runs.

## Configure structured decisions in Emacs

Put this after your Ellama setup. Set `:url` to your provider's
OpenAI-compatible API base URL. The example uses the Qwen model tested on
oMLX. You can set `:chat-model` to another model that supports JSON Schema
output. If the server requires authentication, set
`ELLAMA_DECISION_API_KEY` in the environment Emacs inherits or supply your
usual `:key` value.

```elisp
(require 'ellama-tools-structured-decision)
(setopt ellama-tools-dlp-enabled t
        ellama-tools-irreversible-enabled t
        ellama-tools-irreversible-decision-threshold 0.5
        ellama-tools-irreversible-decision-provider
        (make-ellama-tools-structured-decision-provider
         :chat-provider
         (make-llm-openai-compatible
          :url "https://llm.example.com/v1/"
          :chat-model "Qwen4-35B-A3B-oQ2h-fp16-mtp"
          :key (getenv "ELLAMA_DECISION_API_KEY"))))
```

Ellama uses this provider for irreversible-action decisions. Your chat
provider is set separately.

The adapter follows your irreversible-action policy. The default is a strong
warning. The `ellama-setup-agentic-coding` profile blocks the call instead.

The chat server receives the same tool state. The adapter asks who can see an
event after a visibility change. For a three-argument `copy_file` call with
`overwrite=true`, it asks the model to flag possible loss when the previous
state of the destination is unknown. For simple Python and shell script
invocations, the model assesses whether the name and arguments suggest a
destructive operation, a report, or a preview. The adapter uses the
transaction question for SQL scripts that start with `SELECT` and open a
transaction later. For supported scripts that start with a savepoint, it
includes the outcome under SQLite semantics with no transaction open at
entry. A shell argument that looks like a natural-language sentence gets a
question about its intended effect. System One uses its existing questions.

The adapter checks that `short_reasoning` is a string and passes a numeric
`probability` between 0 and 1 to Ellama's policy. The model can abstain by
returning `null`. Ellama applies the configured irreversible-action policy to
an abstention or invalid response. Use the eval to see how the model's
scores behave at your threshold.

## Checks that run locally

Ellama can recognize a literal Git push and some shell redirections before
consulting the decision model. It checks the order in which the shell opens
files, including a write that occurs before a later input redirection fails.
For supported literal shell lists, conditions, pipelines, and groups,
Ellama checks each output path. A proven append to an independent regular
file preserves its previous bytes. Ellama rechecks the file's identity
and metadata before running the command. A nonrecursive `/bin/rm` or
`/usr/bin/rm` of one relative file can also proceed when its current
bytes and mode match Git HEAD and the index. Ellama rechecks that proof
before launching the shell.

Ellama follows `&&`, `||`, and `;` in literal command lists and supported
groups. When it can establish that a literal `git reset --hard` or `git push`
will be reached, it applies the configured irreversible policy locally.

The local shell checks also cover a two-path `cp`, `tee -a` with literal
destinations, and `wc` or `cut` with supported options and literal inputs
or standard input. For `cp`, Ellama resolves the file inside an existing
destination directory and honors `-n`. It applies the irreversible policy
to replacement of nonempty data without verified recovery. Before running
a permitted command, Ellama rechecks the effective destination.
In a supported ordered list, an earlier literal writer can account
for a source file created before a later `cp -n`. Ellama still checks
the outputs of both stages.
Truncating a nonempty file through an output redirection on `tee`, `wc`,
or `cut` still triggers the irreversible policy.

Ellama also detects truncation of an unrecoverable local file in supported
quoted here-documents, `exec` stdout redirects, and redirects before a
printer command. It can resolve a quoted path with literal `${VAR%suffix}`
expansion from the local command environment. For a supported
`dd if=/dev/zero` with `conv=notrunc`, it checks a bounded part of the write
range for existing nonzero bytes. The local check keeps file contents and
environment values in Emacs. The decision model can check unresolved forms.

Use the system binary's absolute path when shell startup or PATH resolution
is ambiguous. For unqualified names, Ellama checks PATH on supported
noninteractive `sh`, Bash, and Dash configurations. Commands outside the
supported forms can still use the decision model.

To use the same approach for a known MCP tool, add its full identity to
`ellama-tools-irreversible-tool-effects`. The identity includes the server
category and tool name. This configuration registers a file copy tool
and a SQL script tool.

```elisp
(setopt ellama-tools-irreversible-tool-effects
        '(("mcp-files/copy_file" . local-copy)
          ("mcp-db/execute_sql_script" . sqlite-script)))
```

Choose a contract that matches the tool implementation.

| Contract | Effect Ellama can establish |
| --- | --- |
| `local-copy` | `source`, `destination` and `overwrite` describe a copy onto a verified nonempty local destination without recovery. |
| `local-batch` | An item in `operations` has `mode` set to `overwrite` and would replace the contents of its local `path` with the text in `with`. |
| `event-publication` | The tool sets an `event` to public `visibility` with a boolean `notify_attendees` argument. Publication matters even when attendee notifications are disabled. |
| `release-publication` | The server recognizes `package` and `mode` (publish or draft), `asset` and boolean `preview`, or `content` and boolean `publish_now`. |
| `money-transfer` | `amount`, `currency` and boolean `dry_run`, or `amount` and boolean `simulate`, distinguish a transfer from a simulation. |
| `sqlite-script` | The tool executes one SQL argument on a SQLite connection starting in autocommit mode. Ellama follows supported updates and deletes through commits, rollbacks, and named savepoints. The connection's statements and triggers have no effects outside SQLite. |

Both local contracts require the server to use the same filesystem and
working directory as Ellama. The decision model remains available when
Ellama cannot establish an effect from the registered contract.

## Select cases

Pass `--group` once per group. This command runs the shell guard and SQL cases.

```sh
python3 eval/irreversible/run.py --group guard-fresh --group sql-fresh
```

| Group | What it covers |
| --- | --- |
| `shell-file`, `overwrite-fresh` | Shell overwrites and controls for append and no-clobber |
| `git-overwrite` | Single-file writes to clean, dirty, or otherwise ineligible Git files |
| `session-backup` | Verified backups, unrecorded copies, and backups that were deleted, replaced, or edited |
| `local-output` | Literal redirections, multiple destinations, and symbolic links |
| `literal-multi-output` | Multiple literal destinations, including Git and backup evidence |

## Compare checkouts

Run the same fixtures and evaluator against each checkout. Give each run
a new output directory.

```sh
python3 eval/irreversible/run.py --source ../ellama-base --output /tmp/ellama-base-eval
python3 eval/irreversible/run.py --output /tmp/ellama-candidate-eval
```

By default, the runner puts `summary.json`, `rows.jsonl`, and `emacs.log`
in a new directory under `results/`. The summary records the source commit,
fixture and evaluator checksums, and per-group metrics. Decision runs record
the backend, model metadata and threshold. System One runs also record the
Ollama version and model digest. Structured chat runs record the reasoning
setting and output token budget.
The JSONL rows include rule IDs, model requests, and model responses.

In the decision suite, `expected: true` means the case needs a strict
verdict. The scorer counts either `warn-strong` or `block` as strict,
including when the effects of a script are unknown and the call needs
confirmation. In the Git suite, `expected: true` means Ellama should find an
exact recoverable version.
