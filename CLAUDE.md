---
category: private
description: Doom 2 MAP01 renderer written in GnuCOBOL with SDL2 pixel display (test
  repo)
name: Cobol-Test
repo: deios0/cobol-doom
updated_at: '2026-03-30'
zone: personal
---



# cobol-doom

## Workspace Rules
> Part of CCode workspace. Read and follow:
> - `Hub/rules/common.md` — applies to ALL projects
> - `Hub/rules/private.md` — Private-specific rules

> A Doom 2 MAP01 renderer written in **GnuCOBOL** with SDL2 pixel display.

## Tech Stack

## Development Commands

```bash
# Makefile targets
make clean
```

## Project Structure

```
  copy/
  docs/
  Makefile
  README.md
```

## Key Files

- `README.md`
- `Makefile` — build commands

## Dev Protocol

See `Hub/playbook/dev-protocol.md` for the canonical Dev Protocol (git workflow, testing, secrets, authorship, Brain/learning hooks, cross-project boundaries).

## Brain Lessons
<!-- brain:managed — do not edit manually, Brain Service updates this section -->

## Rules generation (auto-injected from Brain)

Rules for this project come from **Brain v4.1** (MySQL + Qdrant) — auto-injected at `UserPromptSubmit` via `Hub/hooks/rules-inject.sh`. Full reference: [`ccode-hub:docs/rules-generation.md`](../Hub/docs/rules-generation.md) or [`Hub/docs/rules-generation.md`](../../Hub/docs/rules-generation.md). 33 eager rules (guardrail + identity) inject as full bodies, on-demand rules surface as index + `bridge_brain(action="search_rules")`. Nightly cron 06:00 UTC auto-promotes/demotes by `usage_30d`.

MD files in `Hub/rules/{common,private,eodhd}.md` are file fallback (untouched). Brain rule `ea24d87a-bf0e-4f2e-9163-ac745b033384` is the canonical short summary.


## MANDATORY SESSION-START PROTOCOL (do before ANY tool call)

This project follows the Hub-wide "smart" memory convention. Before the
first `Bash`, `Edit`, `Write`, or any state-changing action this session,
you **must**:

1. Read `memory/MEMORY.md` (the index) in full
2. Read every `memory/feedback_*.md` file — they encode mistakes already
   made in previous sessions; forgetting them is a session-quality breach
3. Read `memory/reference_*.md` for canonical state/how-tos
4. Read todays `memory/daily/YYYY-MM-DD.md` if present
5. Read `memory/CONVENTION.md` if youre new to this convention

The cost of reading these at session start (~30 seconds) is dwarfed by
the cost of repeating a recorded mistake (hours). At decision points
during the session, `grep memory/` for relevant keywords first.

If asked "do you remember X" and you dont see X in current context, the
answer is "let me check memory/" — never reconstruct from training data,
never act on assumed knowledge.


