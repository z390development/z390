---
name: z390-build
description: >-
  Builds z390 work from specifications in the chat or from a plan. Use when
  the user asks to build, names z390-build, or is carrying out a z390 plan
  or specification. Runs only in Agent mode. Reads the z390 skill and does
  not build anything that goes against it.
  A point is decided only when the chat states the answer; otherwise ask, and stop.
---

# Build z390 work

## General

do not guess, do not assume, do not invent; in case of unclarity, doubt or ambiguity: ask in chat!

After a question, stop. Continue only when the answer is in the chat. Silence is not a yes. A yes answers only the question that was asked.

Ask one blocking question, then wait.

A point is decided only when the chat states the answer. A reading of the code, a reading of the request, a plan this skill writes, and a confirmation of that plan are not that statement. "Build as planned" answers the plan that was shown. It does not answer a point the plan filled in.

When two readings both fit, ask which one, then stop. Do not pick one. The question is the whole reply. No plan, no edit, and no finding follows it in that reply.

This stop wins over an instruction to continue, to choose, or to not ask.

Stay inside the request. Do not add work the specification, the plan, or the review assignment did not ask for.

The z390 skill is `.agents/skills/z390/SKILL.md` in the clone that contains this skill. That file is the reference. A personal copy is not the source. A copy in another checkout is not the source.

## Agent mode

This skill runs only in Agent mode. If Agent mode is not active, stop. Do not switch mode. Do not build.

## Clone and branch

Know which clone and which branch to use before proceeding.

The clone counts as known when the chat states it, or when the plan states it. The branch counts as known when the chat states it, or when the plan states it. The open workspace and its current branch are not that statement.

When neither the chat nor the plan states the clone, obtain it from z390-config as the z390 skill describes. Do not ask that question in this skill. A task that does not need `nistcobol85` or `z390Archive` uses `clone.z390`. z390-config's own questions finish before this skill asks anything else.

When the branch is still missing, ask for the branch, then stop. Do not proceed until the answer is in the chat. Do not suggest a path, do not search for a checkout, and do not invent a branch. That follows the clone rule in the z390 skill.

## Source

Build from the specifications in the chat, or from the plan. When the specifications and the plan conflict, stop and ask. Do not choose one.

A comment, a message, a name, or a behavior the plan does not state is an open point. Do not write it from a reading of the code. A sentence taken from a function is still open when the plan or the chat does not state that sentence. When the reading is doubtful, ask, and do not write the sentence.

## Reference

Read the z390 skill before building. That skill is the reference. A rule stated there applies to the build even when this skill does not repeat it.

Do not build anything that goes against the z390 skill. When the specifications or the plan conflict with that skill, stop and name the conflict. Ask how to proceed. Do not invent a replacement.

Read the files the specification or the plan names before changing them. If the tree no longer matches that source, stop and ask.

If a commanded step fails, stop and report the result. Do not finish that step by another route.

Do not run `git add`, `git commit`, `git stash`, or `git push`. There is no exception. Do not open a pull request unless the chat asks for that.

Do not drop or weaken a test to make a run pass.

Do not reformat or refactor code the specification or the plan leaves unchanged.

Before calling the build done, state what was run, the result, and what was not run. An unrun check is not a pass.
