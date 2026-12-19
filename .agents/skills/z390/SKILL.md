---
name: z390
description: >-
  Provides z390 assembler ecosystem context: upstream repositories, code architecture
  (Java core, HLASM/macros/copy members), assembly/linkage output (.OBJ/.PRN,
  .390/.LST), how DFHRESP/DFHVALUE resolve in assembler vs zCobol, .BAT
  versus bash script conventions (tracing, argument case, and .BAT entry/exit
  structure), the expectation that both bash and bat/PowerShell scripts are
  provided so a machine that can run either flavour can run the product, the
  preference that an LLM-based tool uses a deterministic script when the step
  can be scripted, and the manuals and optable that define instruction results
  and assembler behavior. A clone's path comes from the analyst, through z390-config. Use when the
  user mentions z390, zCobol, cobol, zCics, cics, DFHRESP, DFHVALUE, zVSAM, vsam, NIST, NIST COBOL,
  nistcobol85, z390Archive, www.z390.org, www.z390.info,
  comparing or converting z390 .BAT and bash scripts, Principles
  of Operation, HLASM, an optable, an instruction's result, complete support
  for an instruction
  (definition, assembly, execution, and trace), assembler character data such as a
  character constant, X2C, the ASCII option, or CODEPAGE, or a return code.
---

# z390 Development

## Sites

- **www.z390.org** - Official z390 site (maintained by the user).
- **www.z390.info** - Supplementary site created by a coworker as an addendum.

## Upstream repositories

| Repo | URL | Role |
|------|-----|------|
| Main | https://github.com/z390development/z390 | Core z390 assembler and runtime |
| Archive | https://github.com/z390development/z390Archive | Historical/archived z390 material |
| NIST COBOL 85 tests | https://github.com/z390development/nistcobol85 | Associated NIST-Cobol test suite |

## Skill set

These skills are shared across the team of z390 developers. They are usable across machines and operating systems.

A skill does not name an absolute path. Every path in a skill is relative.

A skill does not name a specific fork.

A skill does not run `git add`, `git commit`, `git stash`, or `git push`. There is no exception.

A skill runs a test only when that test is needed. When more than one test is needed, and those tests can run together, the skill runs them in parallel. `runchecks.sh` and `runchecks.ps1` are the exception that runs the skill checks one after another.

## Clones

Paths in this skill are relative to the z390 checkout in use.

`nistcobol85` and `z390Archive` are separate repositories. Their URLs are in the upstream table.

When the task needs one of those repositories, or a z390 checkout, and the chat does not already contain that clone's path, obtain the path from z390-config. Do not ask that question in this skill. Pass the item name and the question below. The question does not suggest a path.

- `clone.z390`, question `Where is the z390 clone on your machine?`
- `clone.nistcobol85`, question `Where is the nistcobol85 clone on your machine?`
- `clone.z390Archive`, question `Where is the z390Archive clone on your machine?`

The repository is the one the task needs. A task that needs `nistcobol85` uses `clone.nistcobol85`. A task that needs `z390Archive` uses `clone.z390Archive`. A task that needs the main checkout uses `clone.z390`.

Use the string z390-config returns. Do not search parent directories, sibling folders, or the home directory, and do not invent a path.

After the path is known, resolve names inside that clone from that path. Do not treat those names as paths in a different clone.

Suite layout and zCobol adaptations for the NIST suite are in `.agents/skills/nist/SKILL.md`.

Run `BUILD.BAT` or `build.sh` from the root of the checkout in use. Choose the script from `version.txt` as the flavour rule describes.

## Code architecture

- **Java core:** Main implementation lives under the `src` subfolder. Source must run on Java 8. Distribution builds use Java 21.

The major Java components are named `z390.java` with a one-character prefix. The prefix indicates the function:

| Class | Function |
|-------|----------|
| `az390` | assembly |
| `ez390` | execution |
| `gz390` | guam |
| `iz390` | ivp |
| `lz390` | linker |
| `mz390` | macro processing |
| `pz390` | processor |
| `sz390` | svc support |
| `tz390` | tables |
| `vz390` | vsam |
| `z390` | main entry point for interactive use of z390 in its own command window |
- **Assembler layer:** Much additional functionality is written in high-level assembler (HLASM), macros, and copy members, assembled with z390's own assembler. Structured macro extensions are a z390 extension. IBM HLASM does not accept them. `doc/user_guide/z390/structured_macro.md` describes them.
- **zCobol:** Relies heavily on macros and copy members.
- **zCics:** Written almost entirely in assembler (see `cics/` tree in the repo).

z390 SVC numbers are z390's own services. They are not z/OS SVC numbers. A program that needs an operating-system service uses the supplied macros. The index is `doc/getting_started/macro_index.md`. The SVC list is `doc/reference/svc_services.md`.

## Instruction and assembler definitions

When an IBM manual is needed and the chat does not already state where it is, obtain the location from z390-config. Do not ask that question in this skill. Pass the item name and the question below. The question does not suggest a path. Use the string z390-config returns. The copy on the local machine is the one to use. An older edition may no longer be on the IBM site. The latest edition applies.

- `book.Principles of Operation`, question `Where is the Principles of Operation on your machine?`
- `book.HLASM Language Reference`, question `Where is the HLASM Language Reference on your machine?`
- `book.HLASM Programmer's Guide`, question `Where is the HLASM Programmer's Guide on your machine?`

A manual that is not one of those three uses `book.` followed by the title, character for character, and the question `Where is the <title> on your machine?` The title in the item name is the title used for that book.

The result of an executed instruction is defined by IBM's Principles of Operation (PoP, as it is usually called). When an instruction's function or definition has changed over time, the optable in force selects the architecture level and therefore the edition. `tz390` uses that optable to decide which opcode definition is active.

Assembler behavior has its own authorities. The HLASM Language Reference defines the language. The HLASM Programmer's Guide clarifies how those rules are applied. A change to what the assembler accepts is judged against those books. A change to the effect of an executed instruction is judged against the Principles of Operation for the optable in force.

Assembler character data is EBCDIC unless the source asks for ASCII. A character constant produces EBCDIC. A built-in character function that returns a character produces EBCDIC. A byte above `X'7F'` is that unsigned byte in the character. Sign-extending it replaces the character. The ASCII option makes an ordinary `C'...'` constant ASCII. `C!...!` and `CE'...'` are EBCDIC even when that option is on. `C"..."` and `CA'...'` are ASCII regardless of the option. Those forms choose the ASCII side or the EBCDIC side. The code page in force supplies the bytes on the side they select.

The bytes on each side come from the `CODEPAGE` option. The default is `CODEPAGE(ISO-8859-1+IBM1047)`. `NOCODEPAGE` uses the built-in tables. A character constant maps the source character through the ASCII-to-EBCDIC table for the code page in force. `X2C` maps the unsigned hex byte through the EBCDIC-to-ASCII table for that code page. Under IBM1047, and on the usual EBCDIC pages that map the digits the same way, `X2C('F1')` is the character `'1'`. A different EBCDIC code page changes the byte stored for a character those pages do not share, including a byte above `X'7F'`.

The Principles of Operation describe the effects of each instruction on registers, memory, and the PSW. Those effects include the condition code, interruption codes, and any other status the instruction changes. The effects differ by instruction. They are the result. A test that checks the condition code an instruction sets, sets a different condition code first, so a code that was already set cannot pass.

An operation z390 does not fully implement leaves a named program interruption. The code and the test say which one. That interruption is the result.

An undefined instruction, and an instruction z390 does not implement, abends S0C1. `exec_pz390` sets `psw_check` and sets `psw_pic` to `psw_pic_oper` (`0x0c1`) before the opcode case. A case that completes clears `psw_check`. A case that leaves `psw_check` set abends S0C1.

A privileged instruction raises the privileged-operation interruption (`0C2`). `psw_pic_priv` is `0x0c2`. In problem state the case calls `set_psw_check(psw_pic_priv)`.

Where the Principles of Operation state that a special-operation exception occurs, the abend is S0D3. `psw_pic_spec_op` is `0x0d3`. The case clears `psw_check`, calls the setup for that instruction format, and calls `set_psw_check(psw_pic_spec_op)`. `TRAP2`, `SSAR`, `MSTA`, `TRAP4`, `STGSC`, and `LGSC` follow that pattern in `pz390`. A new case for a special-operation exception uses that same call.

## Complete instruction support

Complete support for an instruction requires four elements.

- **Definition.** In `tz390`, in the pertinent optable or optables. Optables are organized incrementally, by PoP release, and are ordered by the hex opcode of the instructions being defined. Optables are listed with the `LIST` suboption of the `optable` or `machine` option in effect.
- **Assembly.** In `az390` each implemented opcode has a branch on a switch statement that contains the code to assemble that instruction from source code.
- **Execution.** In `pz390` each implemented opcode has a branch on a switch statement that contains the code to execute that instruction.
- **Trace.** In trace mode, execution is traced. Each instruction is defined with a trace code that defines how the trace entry is formatted. The code for implementing each trace option must exist, or tracing will fail.

All opcode tables are currently complete and valid. For newer optables, the remaining support is largely lacking.

## Opcode tables

`zopcheck` is the last step of the instruction regression. The bat and bash instruction runners call it after the assemble-and-run tests, and the groovy suite runs it as part of that suite. It assembles the opcode combinations in `zopcheck` and checks the generated code. It runs in the standard suite.

Each `optable` value and each `machine` value the assembler accepts has a case in the optable collection. The program is `rt/mlc/OPTB#`. The case assembles that program with the option and compares the mnemonic table with the saved reference for that architecture. The groovy cases are in `TestOptables.groovy`. The bat and bash runner is `runoptables`. Most of those cases are optional and run when the test mode is `full`. `*All` selects that mode. `optable(UNI)` runs in the standard suite. `360-20` and `S360-20` have a case and no HLASM reference. A new value is accompanied by a case in that collection.

## Source conventions

### Over-engineering

A change does not add needless complexity.

Do not build for a transitional state that is theoretical and not expected to surface in practice. A case the change can reach is still handled. That includes the first, the last, none, and more than one where the change has a range, a count, or an absent case.

Do not give an error a separate path for each situation when one catch-all meets the request. There is no generic rule for whether a distinct error text, or a remaining net around another handler, is a separate path. When that question is due, ask the analyst. Do not choose.

A function, routine, or method that is too small creates a maze instead of structure. Do not split logic that way.

Do not clone a function, routine, or method to vary its behaviour when extending the existing logic with a parameter produces the same effect.

Do not extend a function, routine, or method with so many parameters that the logic becomes convoluted and hard to fathom.

Those last two restrictions overlap. When it is doubtful which form is the clear one, ask the analyst. Do not choose.

### Terminology

Words whose spelling begins with the letters e, m, u, l, in that order, were set aside a few years ago. The words to use are execution and execution engine. `ez390` is the execution part of z390. Its spelling does not begin with those letters in that order. The replacement through the existing code and manuals has not been finished. A line a change does not touch that still uses a set-aside word stays until that line is edited.

### Maintenance logs

Java, macros, copy members, assembler, and COBOL record a change in a maintenance log. A change to an existing file marks each changed line with the issue number. A new file carries the issue number in its change log or header comment. The lines of a new file stay unmarked.

- **Java.** The Maintenance change log uses a line such as `* 2026-08-07 #807 Fix issues flagged by linter`. A changed line in an existing file carries `// #807`.
- **Macros, copy members, and assembler.** The change log uses a `.*` line such as `.* 05/31/24 #500 BRAS not supported when optable DOS is used`. A changed line in an existing file carries `#500` in its comment field.
- **COBOL.** The change log is a `*` comment in the indicator area, such as `      * Repro for issue #825 - SEARCH not generating AT END label.` A COBOL statement has no end-of-line comment field, so a changed line in an existing file carries the issue number on its own `*` comment in the indicator area.

A script does not record a change in a maintenance log. Groovy is a script for this rule.

### Java comments

`src/checkstyle.xml` configures the linter. A comment that is not Javadoc must not begin with `/**`. The linter classifies that opening as Javadoc. A maintenance banner is a block comment, not Javadoc.

### Routine comments

A routine is a functional unit of code in a program or a script. A function and a method are routines. A trap that is not embedded in a routine is a routine. A try construct that is not embedded in a routine is a routine. That construct is the try body together with its catch block, its finally block, or both. A trap, a catch block, or a finally block that is embedded in a routine is part of that routine. It is not a routine of its own. A trap that only names a function is still a routine. The named function is a separate routine.

Every routine, function, or method has a header comment. The header states its purpose, functional where it can and technical where that clarifies, its inputs and outputs, its side effects, and a high-level overview of how it achieves its result. A side effect is a change that persists after the routine ends, other than a defined output. Side effects include a change to a global variable, a record written, and a record read. When there are no inputs, outputs, or side effects, the header says so. "No side effects" is valid only when none of the stated side effects occur. A declared side effect of any subcategory makes a "no side effects" claim an untruth.

A large routine that has multiple blocks of logic has a short comment at the start of each block. That comment links the block to the overview in the header and adds the detail a reader needs for that block.

A data area has a header comment that states the function of the data. A data area is a 01-level or 77-level declaration in COBOL, or a DSECT in assembler. The comment uses that language's comment form.

The header uses the comment form of that language. A Java method header is Javadoc, so it begins with `/**`. A comment that is not Javadoc must not begin with `/**`. A maintenance banner is a block comment. A comment in assembler, a macro, or an assembler copy member starts with `.*` or `*` as appropriate. A COBOL header, including a comment in a COBOL copy member, is a `*` comment in the indicator area. A `.BAT` header uses `rem`. A bash or PowerShell header uses `#`.

These requirements also apply to scripts: `.BAT`, bash, and the PowerShell scripts paired with them. For these rules, groovy is a script language. A groovy routine takes the script header and the script block comment. It does not take a Javadoc header, and it does not record a maintenance log.

In a scripted language, a variable is commented where it is declared, or its comment is in the header of the routine where it is used. One of those two places is enough. The scripted languages are `.BAT`, bash, PowerShell, and groovy.

They apply to a routine the change adds and to a routine whose lines the change edits. In a large routine, they apply to a block the change adds or edits. They apply to a data area the change adds and to a data area whose lines the change edits. They apply to a script variable the change adds and to a script variable whose declaration or uses the change edits. A routine, a block, a data area, or a script variable the change does not touch stays as it stands, including one that does not meet this rule.

A comment the change adds or edits is complete, correct, and current. It matches the code it documents. A comment the change does not touch stays as it stands, including one that does not meet this rule.

### Diagnostics

When code hits an error, it issues an error message. This applies to assembler, macros, COBOL, Java, scripts, and any other code. The message states the error that occurred. It is uniquely tied to the source location where the issue originated.

In assembler and macros, that message is an MNOTE. Each error condition has its own MNOTE text. A condition is not skipped with no MNOTE.

A message from a z390 component starts with the component name and a severity letter. `MZ390E error nnn (file/line) text` is the form. The name is the component, such as MZ390, AZ390, LZ390, EZ390, or TZ390. The letter is I, W, or E. The error number occupies three positions. The location is the source file and line.

I is informational and the return code is 0. W is a warning and the return code is 4. E is an error and the return code is 8. What those codes do is in the return-code section. The code base does not follow this for every existing message. A message that is added or changed follows it.

A Java message that is added, changed, or removed is recorded in `doc/user_guide/z390/z390_messages.md`. The Java source is the authority for the text. The inventory stays in step with that source.

## Return codes

z390 uses the mainframe return codes, in multiples of four. This convention applies to assembler code, macro operation, COBOL programs, and scripts. 0 is ok. 4 is a warning. 8 is an error. 12 is severe. 16 is fatal. A code above 16 is rare and has no standard meaning.

0 continues. 4 is reported as a warning, processing continues, and the return code stays 4. A code of 8 or higher is an error: processing stops and the return code is that value. A script takes its error path and exits with that code. The code base does not follow this everywhere yet.

An `MNOTE` raises the assembly return code to its level. The macro keeps expanding unless its own definition stops with `MEXIT`.

The groovy helpers `asml` and `asmlg` go on to link and run only when the previous stage returned 0. `cblc` returns when `zc390` returns anything other than 0. `cblcl` and `cblclg` continue when `zc390` returns 0 or 4, and then require 0 from the assembler before they link. `cblclg` also requires 0 from the linker before it runs. `bash/cblclg` continues when `zc390` returns 4, and then links only when `mz390` returns 0. This stop is temporary. It stays in force until those helpers continue on 4.

When a test validates that the product produces a warning or an error, that return code is the successful result of the test. The test fails when the code is not the one the case expects. This holds in the groovy, bat, and bash frameworks alike.

A bash runner that uses `set -e` accepts an expected status with `command || test $? -eq N`. Any other status still ends the script. A runner that checks a series of expected errors turns `set -e` off and compares `$?`. The `.BAT` form is `if %ERRORLEVEL% NEQ N goto error`. The bash form also succeeds when the command returns 0, because `||` does not run.

## zVSAM

- Catalogs holding metadata about files and zVSAM clusters are implemented as data-only load modules. They are mapped by DSECTs in the VCDTD macro.
- zVSAM support comes in two flavors. The existing V1 is operational. The planned V2 is a work in progress. Some bits and pieces have been implemented, most code still needs to be developed.
- zVSAM support is governed by the `zvsam` option. The running default in `tz390.java` is `1`. The options table lists `0`. `0` disables zVSAM. `1` enables zVSAM V1. `2` enables zVSAM V2 so V2 changes can be tested. User documentation covers `0` and `1`. `2` stays out of the user docs until enough of V2 works to offer it to users. With `2`, an assembly uses the zVSAM V2 macros and the V1 macros are disabled. For the runtime, it is planned that V1 and V2 are supported in parallel, as needed. `&SYSZVSAM` is a SETA global set from the option.
- Macros are split in three. An umbrella macro with the base name checks the zVSAM option, then throws an error if zVSAM option is 0, or calls the appropriate implementation macro, which bears the same name as the umbrella macro, suffixed with the version number. E.g. ACBD, ACBD1, ACBD2.

## Build procedure

The build procedure is encoded in `BUILD.BAT` (Windows) and `build.sh` (Unix/mac) at the repo root. Both scripts:

1. Build the JAR
2. Use the JAR to assemble all additional materials
3. Run the automated test suite in the `z390test/` folder

A change to `version.txt` is the primary trigger for a release. A release distribution is complete and self-contained. Release notes are generated by GitHub when the release is created. The repository does not keep a `CHANGELOG.md`.

Some components are optional, so that a non-release build can skip them. The zip from such a build is for internal use. `*ALL` selects the optional components; zCics is the most important of these. Tests for an optional component run only when that component was selected for inclusion in the zip.

The distribution is meant to be usable without the repository: its contents must be sufficient to rebuild the complete product. `src` is pure source. It is always part of a distribution, and it cannot be recreated from anything else. This completeness goal is not fully achieved yet.

## Script conventions (`.BAT` and bash)

Most scripts in the z390 environment are available as both bash and bat/PowerShell. They serve end users and developers. Either group runs z390 on a machine that supports at least one of the two.

A development tool, whether LLM-based or not, makes the same assumption. z390 provides scripts for both flavours. When the chosen flavour cannot run, the tool fails. The user decides how to resolve that situation.

Inspect `version.txt` in the clone. When that line ends with CRLF, run the PowerShell version of the script. When that line ends with LF, run the bash version. When the line ends with neither CRLF nor LF, or `version.txt` cannot be read, fail and do not choose a flavour. Start the PowerShell script with `powershell`, then `pwsh`, using `-NoProfile -File` and no execution-policy override. Start the bash script with `bash`. When the chosen interpreter cannot be started, fail. Do not try the other flavour. A failed script does not imply that the other flavour should be tried. Once the script has started, its result stands.

For an LLM-based tool, a deterministic script is preferred when the step can be scripted. The model does only the work that cannot reasonably be scripted.

`.BAT` scripts and bash scripts follow different argument conventions. Those differences belong to each class of script.

### Tracing and argument case

- **`.BAT`:** Habitually implement `tron` and `troff` arguments to enable and disable tracing. Handle arguments case-insensitively, which is what a Windows user normally expects.
- **bash:** Do not implement `tron` / `troff`. The shell `-x` parameter already provides tracing. Treat arguments as case-sensitive, which is what a Linux user normally expects.

### Working directory

Originally, `.BAT` and bash scripts were assumed to be invoked from the repo root. That restriction has since been lifted. As a result, some scripts push/pop the current directory on entry/return, and some still do not.

When maintaining any script, always apply the newer rule: never assume anything about the caller's current working directory; manage it transparently within the script (typically `pushd`/`popd` on Windows, or `cd` to the script-derived repo root on bash, restoring cwd on exit where appropriate).

A bash script that uses `set -e` restores the caller's working directory when a command fails before the normal restore. Under `set -e` that failure returns to the caller immediately.

### Comparing and converting scripts

When comparing a `.BAT` script with its bash counterpart, tracing support (`tron`/`troff` versus `-x`) and argument case sensitivity are expected differences. They do not count as relevant discrepancies.

When converting a `.BAT` script to bash, or a bash script to `.BAT`, build these differences into the converted script so it complies with the expected behaviour of its own class:

- A converted `.BAT` script uses case-insensitive arguments and `tron`/`troff` tracing.
- A converted bash script uses case-sensitive arguments and relies on `-x` for tracing (no `tron`/`troff`).

### .BAT structure

A `.BAT` script logs its entry and its exit with the nesting level and the parameters.

- On entry, after incrementing `z_NestLevel`: `rem ----- Lvl(%z_NestLevel%) Start %0 %1 %2 %3 %4 %5 %6 %7 %8 %9`
- On exit, before `exit /b`: `rem ----- Lvl(%z_NestLevel%) End %0 %1 %2 %3 %4 %5 %6 %7 %8 %9`

A `call` to another `.BAT` checks that script's return code and applies the return-code convention.

An `echo` of a parenthesis writes it as `^(` or `^)`. Without the caret, cmd parses the parenthesis as syntax.

### bash scripts

Quote `$0` wherever it is expanded, as in `"$(dirname "$0")"`. Older scripts still expand `$0` unquoted. A script that is added or changed uses the quoted form.

Tracing is the caller's `bash -x`. A script may turn on `set -x` only while its own trace flag is set. An unconditional `set -x` or `bash -x` left in the script does not belong there.

A bash runner is executable, as the other runners in its directory are.

### Text files

A plain-text file ends with a line-end marker (CR, LF, or CRLF). `bash/checktextfiles` reports a text file that does not. Which files are text is decided by `.gitattributes`.

A z390 source is BOM-less UTF-8, and each character is one byte, except a file whose name marks it EBCDIC. That requirement extends to the inputs and outputs of z390-config `get` and `set`. z390-config rejects a BOM and a character that is not a single byte before the value is stored.

A plain-text file must not contain a byte below `0x20` other than CR, LF, HT, VT, FF, DC1, and EM. `bash/checktextfiles` reports a disallowed control byte or a missing final line ending. `bat/BLDJAR.BAT` runs `bat/CheckTextFiles.PS1` for that check during the build. Those scripts do not report a BOM or a byte at or above `0x80`. This change does not close that gap in those scripts.

### EBCDIC files

An EBCDIC-encoded file must have that encoding expressed in its file name, as `EBCDIC` in capitals. `RRV1.EBCDIC.TF1` is an example.

## Directory options

A directory option replaces the directories already set, unless the value starts with `+`. A leading `+` appends to the directories already set. Directories in one value are separated by `+`. The default macro directory is `mac`.

## Automated regression testing (Groovy)

Groovy scripts that define the full automated regression test suite live under:

`z390test/src/test/groovy/org/z390/test`

(On Windows the same path uses backslashes: `z390test\src\test\groovy\org\z390\test`.)

The bat and bash test collections duplicate the groovy suite.

The regression test requirement applies to the z390 codebase. Scripts associated with an LLM-based tool have their own regression suite. It is separate from the groovy suite under `z390test/`, from the bat and bash collections that duplicate that suite, and from the `.RT` facility.

The suite is implemented alongside the scripts. One runner pair serves every such script: `.agents/skills/checks/run.sh` and `.agents/skills/checks/run.ps1`. They stay the runner pair. Each script has one `checks` directory. The runner takes that directory. A new deterministic script has a bash file and a PowerShell file. Its cases go in that skill's `checks` directory. A new script adds cases. It does not add a runner. `runchecks.sh` and `runchecks.ps1` are the umbrella that runs every checks directory and have no cases of their own.

A normal situation is what happens after a developer pulls the skills and scripts, and the files that go with them, to that developer's local clone. A normal situation includes every machine and operating system the skills support. What happens during development of those skills, scripts, and files is not a normal situation. A case stays while a normal situation can still reach the condition it names. A case is dropped when that condition can no longer occur in a normal situation. A case whose only purpose is development of the skills, the scripts, or the files that go with them is not added. A fixture section, or a separate fixture file, that no remaining case names is dropped with that case. A selftest catalog stays while it still matches the runner. When it is doubtful whether a case is still needed, ask the analyst. Do not choose.

A prepare, build, or review cycle may run against a development version of the skills and scripts, and the files that go with them, on a local clone. That development version is a valid target for the cycle. The keep-and-drop rule still judges a case against a normal situation.

`cases.txt` holds every case. A `name:` line starts each case. The other fields are `key: value`, one field per line. A blank line separates cases. The list is not JSON. A case has the argument list, an optional stdin fixture, an optional starting file, the expected exit code, the expected stdout, the expected stderr text, and the required file result: unchanged, not created, or matching a saved result. When the skill has more than one script, the case names the script with `script:`. A case that omits `script:` uses the only script in that directory. `cases.txt` is the case list. It is not test data.

Each checks directory keeps its test data in one text file, `fixtures.txt`. A section starts with a line of ten `!` characters, one space, and an identifier that is the name that section would have had as a separate file. The body is the following lines, through the line before the next marker, or through end of file. `start:`, `stdin:`, and `body:` name a section. The runner writes that body to a temporary file. `body:` is passed as `--body-file`. `file-contains:` requires the store text to contain that string. `file-lacks:` fails the case when the store text contains that string. `diff-file:` names a section whose identifier is `files/` plus that value. The runner writes that section to a temporary file and passes that path as `--diff-file`. It also writes every section whose identifier contains `/` into the case work directory under that identifier, and runs the case there.

A binary file and an EBCDIC file stay as separate files. Seven fixtures in this collection stay separate files under `files/`, each with a `*.binary.*` name. `.gitattributes` marks that name `-text`. `start-file:` and `stdin-file:` name one of those files. They stay separate because a text file with a line marker would change their bytes. `set-crlf` holds a CR that is part of the input, and a text file would drop it. `set-high` ends in LF after byte `0xE9`, and a text checkout would insert a CR before that LF. `high-byte` has byte `0x80` and no line end, so a line marker would add one. `set-bom` and `bom` start with a BOM. `set-control` and `control` contain byte `0x01`. An EBCDIC file, named with `EBCDIC` as this skill requires, stays separate too. This suite has no EBCDIC fixture.

`cases.txt` and `fixtures.txt` stay text, with LF, because the bash runner reads them as lines.

The runner starts the flavour that `version.txt` selects. When that flavour cannot start, it fails. It uses a temporary directory. A z390-config case uses `--file` and does not read or write `z390-config.json`. An expected exit of 8 is a pass when the case expects 8. The runner exits 0 only when every case matches.

A case that needs a stand-in, such as `gh`, names that stand-in. The runner supplies a stub with a fixed stdout, stderr, and exit code. The stub belongs to the runner, not to the case file.

A case may name one flavour. When it does, only that flavour runs it. The other flavour skips it. A case with no flavour runs on every flavour the runner starts.

Gradle starts the suite in `z390test/`. That is the test JVM's directory. `callZ390` runs the assembler, linker, and execution engine with `project_root` as their directory. Locally `project_root` is the parent of `z390test/`. On the GitHub Action `Z390_PROJECT_ROOT` points at the unpacked distribution. A path the test opens comes from `basePath()`, which makes it absolute from `project_root`. A relative path the assembler or the execution engine opens is resolved from `project_root`. A path that names a machine, or that treats `z390test/` as the assembler's directory, does not belong in a test.

## zCobol compile

A zCobol compile uses `cblc`, `cblcl`, or `cblclg`. The macro step passes `BAL`, `NOLISTCALL`, and `MAXGBL(1500000)`. `SYSMAC` is `zcobol/mac` followed by `mac`, and that value replaces the default. `SYSCPY` names the source directory and `zcobol/cpy`. The groovy `cblc` helper also names `zcobol/mac` on `SYSCPY`. `cblclg` passes `SYS390` on the run step. The groovy helper sets `SYS390` to `zcobol/lib` and the source directory. The bat and bash scripts pass `@zcobol/opt/CBLOPT` and append `SYSCPY` and `SYS390` with a leading `+`.

A test that omits this compile is not the compile these commands run. Options passed after the helper's options are processed later, so a directory option without `+` replaces the path the helper set.

The compile commands are `cblc`, `cblcl`, and `cblclg`. `doc/user_guide/zCOBOL/commands.md` has a heading `zc390clg`, and `zcobol/demo/U.txt` calls that name. `bat/` and `bash/` have no script by that name. There is no `z390clg`.

Assembling with the zCobol `TRACE` option changes the load module and its offsets. Trace an already-built module with the debug script, and pass `sys390` with a leading `+`. `doc/contributing/contributing_zcobol.md` describes that case.

## Saved results

A test that checks an output file compares it with a reference file. A new reference file is a `.TFn` file, such as `.TF1`. The number distinguishes the reference files of one test. An EBCDIC reference file keeps `EBCDIC` in the name. A reference file that already has another suffix keeps that suffix.

Assembler and macro diagnostics are written to the `.ERR` file. Execution output is written to the `.LOG` file. The reference file holds the lines that are part of the result.

A compare of an `.ERR` file drops every line that contains `MZ390` and every line that contains `FID=`. A `FID=` line is the file cross-reference and carries the source path. `IS704` and `OPCD_ERR` compare the remaining lines with the `.TF1` reference, in the groovy test and in the bat and bash runners.

`notiming` keeps a generated file comparable across machines. It omits the z390 version, the J2SE version, and the date from the START line, and it omits the elapsed time and the memory size from the ENDED line. The macro clock is the fixed value 2 January 2005, 22:33:44. A date, a time, a version, and a memory size are not part of the result.

A compare of a `.LOG` file drops the EZ390 start and end lines. A source path in the compared text is not part of the result.

## Execution options

`init` is the default. It fills registers with `X'F4'`, memory with `X'F5'`, and uninitialized program storage with `X'F6'`. `noinit` fills those with low values. `loadhigh` is the default. `noloadhigh` places the load module at hex `8000`. The default `mem` is 1.

A test that depends on uninitialized storage names `init` or `noinit`. Recent instruction runners pass `noinit` together with `noloadhigh`. A run that omits `noloadhigh` is the high-load case when the test also has the `noloadhigh` run. `T714A` is that pair.

A load above the 16MB line needs `rmode31` on that module and a `mem` large enough to include that storage. `mem(32)` is the size `T714A` uses. `rmode31` is on `T714M2`. `mem(32)` is on the `T714A` execution.

## Regression testing (`.RT` files)

`*.RT` files are expected to contain regression testing scripts. These rely on the interactive testing facility, which can be started with the option `test(<ddname>)`, where `<ddname>` is the name of an environment variable holding the exact path and filespec of the script.

During testing, an RT script that uses an absolute address in the `8000` base runs with `noloadhigh`, which places the load module at hex `8000` (for example breakpoint `a 80d6.`). The fill and load options are under Execution options.

It is customary (but not required) to annotate RT scripts with references to the source `.MLC` file. These annotations come in three basic variants:

- `@ nnn` (`at`-space-nr) - refers to a source line in the MLC file
- `@nnn tnnn` (`at`-nr `t`-nr) - the number of instructions traced to reach this location, followed by the trace-length of the next block in instructions
- `mlc@nnn @nnn tnnn` - combines the two forms above

An **EX** or **EXRL** instruction generates 2 trace lines and counts as 2 instructions during tracing.

## Assembly and linkage output

| Phase | Primary output | Listing |
|-------|----------------|---------|
| Assembly | `.OBJ` (object code) | `.PRN` |
| Linkage | `.390` (load module) | `.LST` |

The step log is `.ERR`. The execution log is `.LOG`. A compare of either file is defined under Saved results.

### Listings and problem location

- **`.PRN`** - reports offsets within each CSECT or RSECT.
- **`.LST`** - reports the layout of all CSECTs/RSECTs in the final load module.

To pinpoint a problem location:

1. Use the load module's **`.LST`** file to find the relevant xSECT.
2. Use that program's **`.PRN`** file to find the statement.

If needed, use the **`mcall`** option to enrich the `.PRN` file with all macro entry/exit information.

## DFHRESP / DFHVALUE resolution

How `DFHRESP(...)` and `DFHVALUE(...)` resolve depends on the language path:

### Assembler (HLASM / `az390`)

- **Not** a macro or copy member. There is no `DFHRESP.MAC` / `COPY` for this in the normal assembler path.
- `az390` rewrites `DFHRESP(name)` (and similarly `DFHVALUE(name)`) in expressions to a fixed literal such as `=F'0'` (RPI 626 and later RPIs adding codes).
- Lookup tables live in `src/az390.java` (`dfhresp_type` / `dfhresp_lit`, and the DFHVALUE equivalents). Substitution happens in `calc_lit_or_exp()`.
- Therefore `.PRN` / `.STA` typically show the source text still as `DFHRESP(...)` but do **not** list a DFHRESP macro/copy; object code uses the literal pool.
- Programs like `rt/test/TESTCIC1.MLC` exercise these built-in substitutions and do not need `sysmac(cics+...)`.
- `doc/user_guide/zCICS/zcics_intro.md` attributes this rewrite to mz390. The rewrite is in `az390`.

### zCobol

- DFHRESP values are handled in the zCobol macro/copy layer (e.g. `zcobol/mac/ZC_CALC.MAC` with `&DFHRESP_*` globals, and related copy members such as `zcobol/cpy/ZC_DFHRESP.CPY`), not via the `az390` expression rewrite used by pure assembler.

### Practical tip

- Missing DFHRESP in maclib listings is expected for assembler. To change or add a response code for assembler programs, update the tables in `az390.java` (and keep TESTCIC1 / related tests in sync). For COBOL, update the zCobol DFHRESP tables instead.

## Repo layout (z390 checkout root)

Top-level folders beyond `src/` (Java core):

| Path | Content |
|------|---------|
| `assist/` | Test/demo materials for the assist instructions, which are a non-IBM extension to the assembler |
| `barcode/` | Sample code for demo purposes |
| `bash/` | Main collection of scripts for Unix/mac |
| `bat/` | Main collection of scripts for Windows |
| `bsam/` | Code for testing BSAM access methods |
| `build/` | Artifacts from the build process |
| `cics/` | All CICS materials: sources for building zCics, application transactions, and test cases |
| `demo/` | Basic demo programs |
| `doc/` | Manuals and contributing guides. The Documentation section names which file to open |
| `doc_overrides/` | For GitHub Pages |
| `guam/` | The 3270 support logic that underlies the zCics implementation |
| `jar/` | Artifacts from the build process |
| `linklib/` | Code for common code, callable tools, etc. |
| `mac/` | z390 macros for common functions. These macros duplicate standard functions, but are different from the IBM equivalents for reasons of copyright and IP |
| `mfacc/` | Relates to the MainFrame Assembler Coding Contest and contains solutions that we use as test cases |
| `mvs/` | A copy of the MVS 3.8 open-sourced version of SYS1.MACLIB. These macros can be used with z390 assemblies, but the resulting code is not normally executable under z390 |
| `perl/` | Some minimal Perl support |
| `qsam/` | Code for testing QSAM access methods |
| `rt/` | Regression testing materials |
| `soa/` | Materials for building, testing, demo-ing service-oriented-architecture code |
| `sort/` | Code for testing our zSort utility |
| `structuredmacros/` | Material related to structured macro programming |
| `tests/` | Some basic test programs |
| `vsam1/` | zVSAM support - current operational version |
| `vsam2/` | zVSAM support - early stage of design and development |
| `vse/` | Macros, test, and demo cases for VSE-compatible programs (the bulk is MVS-compatible) |
| `z390test/` | Automated testing materials. Groovy regression scripts: `src/test/groovy/org/z390/test` |
| `zcobol/` | All the non-Java zCobol materials (macros, test cases, etc.) |
| `zopcheck/` | Opcode-table check run at the end of the instruction regression |
| `zpar/` | Code for use with tracing - see `zpar_doc.txt` for details |

## Documentation

The manuals live in `doc/`. Open the page for the area under change. This skill states the working rules and does not restate the manuals.

- Assembler options, defaults, trace letters, and the machine and optable synonyms: `doc/user_guide/z390/z390_options.md`. This skill states the option values that tests and reviews depend on.
- File-type meanings: `doc/user_guide/z390/z390_filetypes.md`. The CSECT-relative `.PRN` and the load-module `.LST` are under Assembly and linkage output. Saved-result compares are under Saved results.
- Java message inventory: `doc/user_guide/z390/z390_messages.md`. The rule for keeping it current is under Diagnostics.
- Command index: `doc/user_guide/z390/commands.md` and `doc/user_guide/zCOBOL/commands.md`. The zCobol compile commands are under zCobol compile.
- zCobol options and internals: `doc/user_guide/zCOBOL/zCOBOL_options.md` and `doc/user_guide/zCOBOL/zCOBOL_System_Programmer_Guide.md`. REPLACE, SORT, and STRING: `doc/design/zCOBOL/`.
- zCICS behavior: the markdown guides under `doc/user_guide/zCICS/`. `doc/user_guide/zCICS/index.md` links several of those topics to PDFs on www.z390.org. Use the markdown files. Sequential-terminal operation: `doc/contributing/contribute_cics.md` and `doc/contributing/cics_regression_testing.md`.
- zVSAM V1: `doc/user_guide/zVSAM/`. zVSAM V2 is early work in progress. Its design pages are under `doc/design/zVSAM/`. Open them for V2 work. They describe the design under construction.
- Supplied macros: `doc/getting_started/macro_index.md` and `doc/reference/`.
- Build, Java levels, Gradle invocations, `bash/bumpver`, and the GPL preamble: `doc/contributing/contribute_code.md`.
- Doc prose, product names, and the mkdocs preview: `doc/contributing/contribute_docs.md`.
