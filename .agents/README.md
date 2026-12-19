# LLM tools

The files under `.agents` are the skills and scripts an LLM-based tool uses for z390. `.agents/skills/z390/SKILL.md` is the reference. A rule stated there applies to this suite.

These scripts are separate from the groovy suite under `z390test/` and from the bat and bash collections that duplicate that suite. They are separate from the `.RT` regression facility.

## Skills

| Skill | Role |
| --- | --- |
| `skills/z390` | Ecosystem reference for every other skill |
| `skills/z390-config` | Stores and retrieves one string for a named item |
| `skills/z390-review` | Reviews a change through six lenses and records findings |
| `skills/z390-prepare` | Prepares a plan. Plan mode only |
| `skills/z390-build` | Builds from the chat or from a plan. Agent mode only |
| `skills/nist` | NIST COBOL 85 suite context |

A skill does not name an absolute path or a specific fork.

## Deterministic scripts

A step that can be scripted is a script. The model does the work that cannot be scripted. Each script has a bash file and a PowerShell file.

| Script | Directory |
| --- | --- |
| `z390-config.sh`, `z390-config.ps1` | `skills/z390-config/scripts` |
| `z390-findings-manager.sh`, `z390-findings-manager.ps1` | `skills/z390-review/scripts` |
| `z390-diff-prep.sh`, `z390-diff-prep.ps1` | `skills/z390-review/scripts` |

Inspect `version.txt` in the clone. When that line ends with CRLF, run the PowerShell version of the script. When that line ends with LF, run the bash version. When the line ends with neither CRLF nor LF, or `version.txt` cannot be read, fail and do not choose a flavour. Start the PowerShell script with `powershell`, then `pwsh`, using `-NoProfile -File` and no execution-policy override. Start the bash script with `bash`. When the chosen interpreter cannot be started, fail. Do not try the other flavour. A failed script does not imply that the other flavour should be tried. Once the script has started, its result stands.

Bash arguments are case-sensitive. PowerShell arguments are case-insensitive. `tron` and `troff` are PowerShell trace switches. Bash does not implement them.

`z390-config` `get` and `set` read and write the JSON file beside that skill. The caller contract is `skills/z390-config/SKILL.md`. A review reads and writes finding comments only through `z390-findings-manager`. That contract is `skills/z390-review/SKILL.md`. `z390-diff-prep` reads a diff and prints the body of each bash function, PowerShell function, or Java method the diff adds or alters, and each added hunk of every other changed file. It drops markdown, `cases.txt`, `fixtures.txt`, and `*.binary.*`. The caller contract is the over-engineering paragraph in `skills/z390-review/SKILL.md`.

## Regression cases

One runner pair serves every such script: `skills/checks/run.sh` and `skills/checks/run.ps1`. Each script has one `checks` directory. The runner takes that directory. A new script adds cases. It does not add a runner. A case or fixture the z390 skill marks unneeded is dropped. When that directory's skill has more than one script, each case names the script with `script:`. A case that omits `script:` uses the only script.

`cases.txt` holds every case. A `name:` line starts each case. The other fields are `key: value`, one field per line. A blank line separates cases. The z390 skill states the section marker, the file results, and which files stay separate.

`run.sh` runs the bash cases in one checks directory. `run.ps1` runs the PowerShell cases in that directory. A case may name one flavour. When it does, only that flavour runs it. The runner exits 0 only when every case it runs matches. An expected exit of 8 is a pass when the case expects 8.

`runchecks.sh` and `runchecks.ps1` sit in `.agents`. Each runs every `skills/*/checks` directory that contains `cases.txt`, one after another, and stops when a directory fails. They are not yet called from the groovy, bat, or bash product suites. `runchecks.sh` and `runchecks.ps1` are the umbrella that runs every checks directory and have no cases of their own.

Inspect `version.txt` as the start rule describes. When it ends with CRLF, run `runchecks.ps1`. When it ends with LF, run `runchecks.sh`. When the chosen runner cannot be started, or `version.txt` does not choose a flavour, the run has failed. Do not run the other runner.
