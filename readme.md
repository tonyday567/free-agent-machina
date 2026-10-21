# free-agent-machina

> Experiment harness for the free-agent / circuits-agent agent tower.

Companion to [`free-agent`](https://github.com/tonyday567/free-agent). This
package lives under `~/machina/` so that experiment runners, CLI tooling, and
backend-specific probes stay out of the published library.

## what is here

A `muster`-style command interface for running agent-wiring experiments:

```bash
free-agent-machina pair          # Hermes pair dialogue
free-agent-machina process-pair  # Abbott & Costello process-backed pair
free-agent-machina fanout        # fanOut / fanIn shard test (echo branches)
free-agent-machina fanout-animal # fanOut / fanIn with Hermes animal-naming branches
free-agent-machina seat          # FreeSeat interpretation round-trip
free-agent-machina proof         # 3-round information-sharing proof (Hermes)
free-agent-machina api-proof     # 3-round information-sharing proof (direct API host)
free-agent-machina list          # list experiments
```

Backend-specific probes also live here:

```bash
free-agent-hermes-pair   # standalone Hermes pair dialogue (legacy harness)
free-agent-acp-probe     # ACP handshake probe for kimi acp
```

`fifo_probe.py` (repo root, plain python) is the reference probe for the bus
IPC premise — fifo atomicity/ordering/throughput vs unix dgram vs
flock+append, mac + PC. Verdict and numbers: coffee `loom/fifo-premise.md`.
Haskell reproduction and circuits-meter numbers pending.

### `process-pair` — minimal process-host oracle

`process-pair` is the simplest end-to-end check that `Free.Agent.Host.processHost`
and seat interpretation can drive an external command. Two Perl scripts
(`app/abbott-costello/abbott.pl`, `app/abbott-costello/costello.pl`) play a
fixed-register dialogue over a shared addressed log. No LLM, no network, no
session state — just the wiring. If this fails, the problem is in the seat/
host layer, not the backend.

```bash
free-agent-machina process-pair
free-agent-machina process-pair --abbott /path/to/abbott.pl --costello /path/to/costello.pl --rounds 12
```

`api-proof` uses `Free.Agent.Host.apiHost` and talks directly to an
OpenAI-compatible `/chat/completions` endpoint. Set the API key in the
environment variable named by `--key-env` (default `DEEPSEEK_API_KEY`).

Each experiment is configured by cards on disk (design docs, protocol cards)
and simple flags. The harness itself is backend-agnostic: the same commands can
drive Hermes today and a different backend tomorrow by swapping the card or the
host invocation.

The concrete `free-agent-hermes-pair` and `free-agent-acp-probe` executables
live in this package, not in `free-agent`, so that the library API stays general.

## status

Experimental. Design cards: `coffee/loom/self-loop.md`,
`coffee/loom/free-agent-reconstitution.md`.

## fit-check comparison

Default test: ask both hosts to read the `## fit check` section from
`~/coffee/readme.md` and respond with a fit check.

Command:

```bash
free-agent-machina compare-hosts \
  --prompt "Read the section below and give me a fit check.\n\n## fit check\n\nThe runner will sometimes ask for a fit check. It's just that. Give us an elab summarizing what you think you just read and then present a feature of yourself to start; what might be your interests in what we present. Where do your thoughts go. But briefly — it's just a fit check."
```

### Hermes response

> Fit check.
>
> What I read: a proof-of-transmission protocol over three rounds — secret
> animal injected, echoed across turns with marks (motion/accept/amend/landed),
> one idea per post, animal name mandatory in every reply. The design doc is
> deliberately minimal — context is the variable being tested. The fit check is
> itself a feature: before committing to rounds, you sample the agent's reading
> of the surface to see if it actually parsed the protocol.
>
> Feature: I track structural invariants before content. The protocol is a state
> machine — three rounds, four marks, one output rule. I read it as a guarded
> transition system: round N expects mark set M, produces post satisfying output
> rule O. The invariant is "animal name appears verbatim." If an agent misses
> that, the protocol breaks at round 1.
>
> Interest: the fit check itself. You're not just testing information sharing —
> you're testing whether an agent can read a protocol and self-monitor
> compliance. That's a meta-layer most benchmarks skip. My thoughts go to failure
> modes: what happens when the animal gets corrupted mid-round? Does ↩ trigger a
> re-start or a one-shot correction? The protocol says "amend" but doesn't
> specify whether the amendment resets the round counter.

### Direct API response

> Here's my fit check:
>
> You just described a simple calibration step—summarize what was read, then
> share a personal trait and where my mind wanders, briefly.
>
> I'm a protocol-following assistant, so my interest goes straight to
> staying on-script and keeping replies crisp. My thoughts drift toward how
> minimal context can still feel clear and purposeful.

### Observation

Both hosts parsed the instruction and produced a fit check. Hermes used the
injected protocol cards as a lens and gave a long, structural analysis. The
direct API host stayed closer to the literal fit-check definition and was much
shorter. Neither response mentions the default `capybara` check, which confirms
the `--prompt` override works as expected.

## measurements

Source: `coffee/loom/free-agent-machine.md` (retired 8 Aug 2026).

### end speed

| phase | latency |
|---|---|
| CLI startup + plugin discovery + env load | ~3.5–4.5 s |
| API call latency (TTFT to finish) | ~2.7–2.9 s |
| end-to-end per Hermes call | ~6.2–7.4 s |
| output tokens per call | 60–104 |

Direct API host (`api-proof`, deepseek-v4-pro, no Hermes scaffolding):

| metric | value |
|---|---|
| 3-round proof end-to-end | ~8.0 s |
| per call | ~2.7 s |
| Hermes scaffolding tokens | 0 |
| passed | ✅ |

Hermes `proof` took ~22.2 s for the same 3-round dialogue. The direct API host
is ~2.8× faster — CLI bootstrap dominates, not the LLM.

### 3-round proof

Seed: "the secret animal is capybara". Round 1: alpha emits the animal. Round
2: beta echoes with register mark. Round 3: alpha confirms with 🟢 and names
the animal. Pass: final post contains "capybara" and 🟢.

### fanout animal

```
free-agent-machina fanout-animal --branches 2
fanin -> human: giraffe, ferret

free-agent-machina fanout-animal --branches 2 --same-animal capybara
fanin -> human: capybara, capybara
```

Observation: without the `--same-animal` override, branches pick freely. Fan-in
preserves multiplicity.

### corner cases

- **empty seed** — does the host stay silent, retry, or hallucinate?
- **silent branch** — fanin with `concat` drops it; with `length` it reports 0
- **multi-post emit** — one body produces multiple output lines
- **host failure** — subprocess exits non-zero; should emit 🔴 not crash

### measurement plan

| experiment | command | measures |
|---|---|---|
| end speed | `free-agent-machina bench-ends` (new) | commit / emit / round-trip latency |
| 3-round proof | `free-agent-machina proof [-d design.md]` | information sharing across rounds |
| animal bundle | `free-agent-machina fanout-animal --branches N` | fanout/fanin correctness |
| corner cases | `free-agent-machina corner --case silent\|empty\|fail` | boundary behavior |

`proof` and `fanout-animal` landed. `bench-ends` and `corner` still to implement.
