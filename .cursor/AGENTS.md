# Agents

Work under `.cursor` follows `.cursor/skills/z390/SKILL.md`. Read that file before changing this tree. A rule stated there applies even when this file does not repeat it.

The skills and the deterministic scripts in this directory are the LLM tools suite. The map of that suite is `.cursor/README.md`.

A skill does not run `git add`, `git commit`, `git stash`, or `git push`. There is no exception.

A skill runs a test only when that test is needed. When more than one test is needed, and those tests can run together, the skill runs them in parallel. `runchecks.sh` and `runchecks.ps1` are the exception that runs the skill checks one after another.

A new deterministic script has a bash file and a PowerShell file. Its cases go in that skill's `checks` directory. A new script adds cases. It does not add a runner. `runchecks.sh` and `runchecks.ps1` are the umbrella that runs every checks directory and have no cases of their own. When the skill has more than one script, the case names it with `script:`. `skills/checks/run.sh` and `skills/checks/run.ps1` stay the runner pair.

These cases are not the groovy suite under `z390test/`, not the bat and bash collections that duplicate that suite, and not the `.RT` facility.

In case of unclarity, doubt, or ambiguity, ask in the chat. After a question, stop. Silence is not a yes.
