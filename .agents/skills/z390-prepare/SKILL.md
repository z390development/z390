---
name: z390-prepare
description: >-
  Prepares a plan for z390 work. Use when the user asks for a plan, names
  z390-prepare, or is preparing a z390 change. Runs only in Plan mode. Reads
  the z390 skill and does not plan a step that conflicts with it.
  A point is decided only when the chat states the answer; otherwise ask, and stop.
---

# Prepare a z390 plan

## General

do not guess, do not assume, do not invent; in case of unclarity, doubt or ambiguity: ask in chat!

After a question, stop. Continue only when the answer is in the chat. Silence is not a yes. A yes answers only the question that was asked.

Ask one blocking question, then wait.

A point is decided only when the chat states the answer. A reading of the code, a reading of the request, a plan this skill writes, and a confirmation of that plan are not that statement. "Build as planned" answers the plan that was shown. It does not answer a point the plan filled in.

When two readings both fit, ask which one, then stop. Do not pick one. The question is the whole reply. No plan, no edit, and no finding follows it in that reply.

This stop wins over an instruction to continue, to choose, or to not ask.

Stay inside the request. Do not add work the specification, the plan, or the review assignment did not ask for.

The z390 skill is `.agents/skills/z390/SKILL.md` in the clone that contains this skill. That file is the reference. A personal copy is not the source. A copy in another checkout is not the source.

## Plan mode

This skill runs only in Plan mode. If Plan mode is not active, stop. Do not switch mode. Do not write the plan.

## Clone and branch

Know which clone and which branch to use before proceeding.

The clone counts as known when the chat states it. The branch counts as known when the chat states it. The open workspace and its current branch are not that statement.

When the chat does not state the clone, obtain it from z390-config as the z390 skill describes. Do not ask that question in this skill. A task that does not need `nistcobol85` or `z390Archive` uses `clone.z390`. z390-config's own questions finish before this skill asks anything else.

When the branch is still missing, ask for the branch, then stop. Do not proceed until the answer is in the chat. Do not suggest a path, do not search for a checkout, and do not invent a branch. That follows the clone rule in the z390 skill.

## Reference

Read the z390 skill before planning. That skill is the reference. A rule stated there applies to the plan even when this skill does not repeat it.

Separate what is decided from what is still open. An open point is a question in the chat. It is not a step in the plan, and it is not a sentence that says the plan chose it. It does not become a filled-in step. Confirming the plan does not close a point that was never asked.

Name the companion work the z390 skill requires for this change, including tests, both script flavours, maintenance marks, and doc updates when that skill requires them.

Name the check that shows the result, and the result that shows it failed.

Leave the tree unchanged. Preparing a plan does not start the build.

Do not plan a step that conflicts with the z390 skill. When the request conflicts with that skill, stop and name the conflict. Ask how to proceed. Do not invent a replacement step.
