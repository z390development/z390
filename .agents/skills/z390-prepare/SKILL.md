---
name: z390-prepare
description: >-
  Prepares a plan for z390 work. Use when the user asks for a plan, names
  z390-prepare, or is preparing a z390 change. Runs only in Plan mode. Reads
  the z390 skill and does not plan a step that conflicts with it.
  A decision is settled when the chat states the choice. Wording that carries a stated choice may be drafted. Otherwise ask, and stop.
---

# Prepare a z390 plan

## General

do not guess, do not assume, do not invent; in case of unclarity, doubt or ambiguity: ask in chat!

After a question, stop. Continue only when the answer is in the chat. Silence is not a yes. A yes answers only the question that was asked.

Ask one blocking question, then wait.

A decision is settled when the chat states the choice. A reading of the code and a reading of the request do not settle a choice the chat has not stated. When the choice is stated, this skill drafts the wording that carries it and shows that wording in the plan. Confirming the plan accepts the drafts the plan showed.

When two readings both fit, ask which one, then stop. Do not pick one. The question is the whole reply. No plan follows it in that reply.

This stop wins over an instruction to continue, to choose, or to not ask. It applies to an unsettled choice. It does not stop the drafting of wording for a choice the chat has stated.

Stay inside the request. Do not add work the specification, the plan, or the review assignment did not ask for.

The z390 skill is `.agents/skills/z390/SKILL.md` in the clone that contains this skill. That file is the reference. A personal copy is not the source. A copy in another checkout is not the source.

## Plan mode

This skill runs only in Plan mode. If Plan mode is not active, stop. Do not switch mode. Do not write the plan.

## Clone and branch

Know which clone and which branch to use before proceeding.

A development version on that local clone is a valid target for this plan.

The clone counts as known when the chat states it. The branch counts as known when the chat states it. The open workspace and its current branch are not that statement.

When the chat does not state the clone, obtain it from z390-config as the z390 skill describes. Do not ask that question in this skill. A task that does not need `nistcobol85` or `z390Archive` uses `clone.z390`. z390-config's own questions finish before this skill asks anything else.

When the branch is still missing, ask for the branch, then stop. Do not proceed until the answer is in the chat. Do not suggest a path, do not search for a checkout, and do not invent a branch. That follows the clone rule in the z390 skill.

## Reference

Read the z390 skill before planning. That skill is the reference. A rule stated there applies to the plan even when this skill does not repeat it.

Separate what is decided from what is still open. An open choice is a question in the chat. It is not a step in the plan. Wording that carries a stated choice is drafted in the plan. Confirming the plan accepts those drafts. Confirming the plan does not close a choice that was never asked.

Name the companion work the z390 skill requires for this change, including tests, both script flavours, maintenance marks, and doc updates when that skill requires them.

When the change makes an LLM-suite case or fixture unneeded under the z390 skill, the plan names that case and that fixture as a drop.

Name the check that shows the result, and the result that shows it failed.

Leave the tree unchanged. Preparing a plan does not start the build.

Do not plan a step that conflicts with the z390 skill. When the request conflicts with that skill, stop and name the conflict. Ask how to proceed. Do not invent a replacement step.
