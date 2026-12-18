# free-agent-machina

> Experiment harness for the free-agent / circuits agent tower.

Companion to [`free-agent`](https://github.com/tonyday567/free-agent). This
package lives under `~/machina/` so that experiment runners, backend-specific
probes, and native-artifact readers stay out of the published library.

## process smoke test

`process-pair` connects two external Perl processes through addressed,
ancestry-linked posts. Abbott and Costello play a fixed-register dialogue; no
LLM, network, native session, or provider credential is involved. Each process
uses the current free-agent `Backend` session interface, and the harness closes
both sessions on exit.

```bash
free-agent-machina process-pair
free-agent-machina process-pair \
  --abbott /path/to/abbott.pl \
  --costello /path/to/costello.pl \
  --rounds 12
```

The scripts are in `app/abbott-costello/` and require Perl's
`Parse::RecDescent`. A ten-second no-event deadline bounds each process turn.
This is a smoke test of process execution, addressing, reply construction, and
ancestry rather than a model-quality exercise.

## native evidence

`Free.Agent.Machina.Evidence` reads Gateway event streams, Hermes `state.db`,
Kimi `wire.jsonl`, ACP JSON-RPC transcripts, and OpenAI-compatible responses.
Each substrate has its own projection; there is no common transcript schema and
no backend selection policy.

```bash
# Provider-free replay. Repeat --gateway or --acp to compare multiple turns.
free-agent-evidence --gateway prompt-1/raw-output.txt --gateway prompt-2/raw-output.txt
free-agent-evidence --hermes-db state.db --hermes-session SESSION_ID
free-agent-evidence --kimi wire.jsonl --acp acp-transcript.jsonl
free-agent-evidence --direct-response response.json
```

When Gateway and Hermes inputs are supplied together, the report compares the
`run.completed` assistant/tool messages with the corresponding database rows.
Hermes reading requires the `sqlite3` executable and opens the database with
`immutable=1`.

The capture exercise uses the same executable:

```bash
free-agent-evidence --live --root NEW_ROOT --home DISPOSABLE_HOME --backend BACKEND
```

Live capture needs explicit `--live`; replay does not contact a provider.
`--direct-probe http://127.0.0.1:PORT/v1` makes one explicitly loopback-only
direct request and preserves its native response. The current direct adapter
accepts message content but does not own a tool-call turn loop.

Run the local evidence witnesses with:

```bash
cabal run free-agent-evidence-axioma
```

## JSON decoder probe

`json-decode-probe` checks JSONL files with `Circuit.Parser.Json.decodeJson`
and reports successful and failed row counts.

```bash
cabal run json-decode-probe -- path/to/log.jsonl
```

## status

Experimental. The active evidence and substrate exploration card is
`coffee/loom/free-agent-gateway-evidence-machina.md`.
