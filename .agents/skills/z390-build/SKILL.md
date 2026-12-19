---
name: z390-build
description: >-
  Builds z390 work from specifications in the chat or from a plan. Use when
  the user asks to build, names z390-build, or is carrying out a z390 plan
  or specification. Runs only in Agent mode. Reads the z390 skill and does
  not build anything that goes against it.
  A decision is settled when the chat states the choice. Wording that carries a stated choice may be drafted. Otherwise ask, and stop.
---

# Build z390 work

## General

do not guess, do not assume, do not invent; in case of unclarity, doubt or ambiguity: ask in chat!

After a question, stop. Continue only when the answer is in the chat. Silence is not a yes. A yes answers only the question that was asked.

Ask one blocking question, then wait.

A decision is settled when the chat states the choice. A reading of the code and a reading of the request do not settle a choice the chat has not stated. "Build as planned" accepts the drafts the plan showed. Write those drafts. Do not ask for their wording again.

When two readings both fit, ask which one, then stop. Do not pick one. The question is the whole reply. No edit follows it in that reply.

This stop wins over an instruction to continue, to choose, or to not ask. It applies to an unsettled choice. It does not stop the writing of wording the plan showed for a stated choice.

Stay inside the request. Do not add work the specification, the plan, or the review assignment did not ask for.

The z390 skill is `.agents/skills/z390/SKILL.md` in the clone that contains this skill. That file is the reference. A personal copy is not the source. A copy in another checkout is not the source.

## Agent mode

This skill runs only in Agent mode. If Agent mode is not active, stop. Do not switch mode. Do not build.

## Clone and branch

Know which clone and which branch to use before proceeding.

A development version on that local clone is a valid target for this build.

The clone counts as known when the chat states it, or when the plan states it. The branch counts as known when the chat states it, or when the plan states it. The open workspace and its current branch are not that statement.

When neither the chat nor the plan states the clone, obtain it from z390-config as the z390 skill describes. Do not ask that question in this skill. A task that does not need `nistcobol85` or `z390Archive` uses `clone.z390`. z390-config's own questions finish before this skill asks anything else.

When the branch is still missing, ask for the branch, then stop. Do not proceed until the answer is in the chat. Do not suggest a path, do not search for a checkout, and do not invent a branch. That follows the clone rule in the z390 skill.

## Source

Build from the specifications in the chat, or from the plan. When the specifications and the plan conflict, stop and ask. Do not choose one.

A comment, a message, a name, or a behavior the plan does not state is an open point. Do not write it from a reading of the code. A sentence taken from a function is still open when the plan or the chat does not state that sentence. When the reading is doubtful, ask, and do not write the sentence. Wording that the plan shows for a stated choice is not an open point. Write that wording.

## Reference

Read the z390 skill before building. That skill is the reference. A rule stated there applies to the build even when this skill does not repeat it.

Do not build anything that goes against the z390 skill. When the specifications or the plan conflict with that skill, stop and name the conflict. Ask how to proceed. Do not invent a replacement.

Read the files the specification or the plan names before changing them. If the tree no longer matches that source, stop and ask.

If a commanded step fails, stop and report the result. Do not finish that step by another route.

Do not run `git add`, `git commit`, `git stash`, or `git push`. There is no exception. Do not open a pull request unless the chat asks for that.

Do not drop or weaken a test to make a run pass.

A case or fixture the plan names as a drop under the z390 skill is removed. That removal is not a drop to make a run pass.

Do not reformat or refactor code the specification or the plan leaves unchanged.

A plain-text file this build writes ends with a line-end marker (CR, LF, or CRLF), as the z390 skill requires. Before calling the build done, inspect `version.txt` as the z390 skill describes. When it ends with CRLF, run `bat/CheckTextFiles.PS1 *Changed`, starting PowerShell as that skill describes. When it ends with LF, run `bash/checktextfiles '*Changed'`. When the chosen checker cannot be started, or `version.txt` does not choose a flavour, the build is not done. Do not run the other checker. An omitted argument, or `*All`, keeps the checkers' current behaviour of scanning every tracked file. A missing final line-end on a file `*Changed` checks means the build is not done.

Before calling the build done, state what was run, the result, and what was not run. An unrun check is not a pass.
