---
name: z390-review
description: >-
  Reviews z390 pull requests through six lenses: defect registration,
  maintenance documentation, doc-folder documentation, regression testing,
  correctness and completeness, and security. Stays on the change at hand, except for the searches this skill names. Reads keyed comments before each pass, assigns
  each finding a key and a status, and on a follow-up reports whether open
  findings are resolved, reopens a resolved finding that stands again, and
  records a new finding in a new GitHub comment. On a follow-up, a status
  change or an added paragraph is written into that finding's existing GitHub
  comment. The finding text from prior rounds stays as it stands. Obtains an
  IBM manual as the z390 skill describes before it closes a
  review that needs one. Writes to the pull request only after the findings
  are in the chat and the analyst replies Yes. The review reads and applies
  the z390 skill. The update step runs the findings manager the start rule
  names, and no other means. Use
  when creating or reviewing a z390 pull request, GitHub issue, or test case,
  or when the user mentions z390-review, z390 PRs, or the groovy, bat, and bash
  test frameworks.
  A decision is settled when the chat states the choice. Wording that carries a stated choice may be drafted. Otherwise ask, and stop.
---

## General

Applies to the entire review process, not to any one lens: do not guess, do not assume, do not invent; in case of unclarity, doubt or ambiguity: ask in chat!

After a question, stop. Continue only when the answer is in the chat. Silence is not a yes. A yes answers only the question that was asked.

Ask one blocking question, then wait.

A decision is settled when the chat states the choice. A reading of the code and a reading of the request do not settle a choice the chat has not stated. A finding states the defect the lens found. Its wording may be drafted.

When two readings both fit, ask which one, then stop. Do not pick one. The question is the whole reply. No finding follows it in that reply.

This stop wins over an instruction to continue, to choose, or to not ask. It applies to an unsettled choice. It does not stop the drafting of a finding whose defect the lens has settled.

A child stop is a question to the analyst. It is not a finding, and it is not dropped. A finding a child returns is in the report, or the parent asks before leaving it out. A severity the skill does not settle is a question.

Stay inside the request. Do not add work the specification, the plan, or the review assignment did not ask for.

The z390 skill is `.agents/skills/z390/SKILL.md` in the clone that contains this skill. That file is the reference. A personal copy is not the source. A copy in another checkout is not the source.

Do not modify the product tree under review. The review reports. It does not fix the code.

A development version of the change on a local clone is a valid target for this review.

The parent reads the z390 skill and applies it throughout. A Lens 5 child uses the excerpt in its prompt. That skill holds the general z390 rules. A rule stated there applies even when this skill does not repeat it.

The review uses the execution terms the z390 skill names.

When a case is governed by an IBM manual, obtain that copy as the z390 skill describes. The review does not ask for the book itself. When z390-config must ask, that book question is the only question in that message. That message does not ask to publish and does not create a comment. Lenses that do not need the book may already have run. The completeness child of Lens 5 runs after the copy has been read. Keys are assigned only after that child has returned with no case left unjudged, or the analyst has left those cases open. An unjudged case is a stop. It is not a finding and it is not a footnote. If the analyst says to publish with those cases left open, the report states that choice. Only then may the publish question be asked.

## Scope

For every lens except the Lens 5 four-look search child and the Lens 5 copy child, restrict the review to the changes at hand. Those two children stay inside the searches this skill names. The z390 code base has considerable technical debt. Going beyond the change at hand easily deteriorates into an attempt to flag everything.

Run the findings manager for every step below that reads or writes a finding comment. The scripts are `scripts/z390-findings-manager.sh` and `scripts/z390-findings-manager.ps1`, in the directory that contains this skill. Inspect `version.txt` in the clone. When that line ends with CRLF, run the PowerShell version of the script. When that line ends with LF, run the bash version. When the line ends with neither CRLF nor LF, or `version.txt` cannot be read, fail and do not choose a flavour. Start the PowerShell script with `powershell`, then `pwsh`, using `-NoProfile -File` and no execution-policy override. Start the bash script with `bash`. When the chosen interpreter cannot be started, fail. Do not try the other flavour. A failed script does not imply that the other flavour should be tried. Once the script has started, its result stands. The diagnosis names each start attempt of the chosen flavour and includes the error from each. For PowerShell those attempts are `powershell`, then `pwsh`. For bash the attempt is `bash`. That diagnosis is not posted to GitHub.

Before the lenses, when the review has a pull request, locate and retrieve its finding comments by running the findings manager the start rule names, with `--repo owner/repo --pr NUMBER`. The script prints each finding comment's id, key, status, and full body. When the script cannot be started, or it exits non-zero, this step has failed. Report the diagnosis and stop. Do not locate the comments by another route. Retry only when the analyst explicitly asks for a retry, and then only by running this same operation again. A keyed comment begins with a Key line and a Status line in the form this skill writes. Each finding has one GitHub comment. The current status of a key is the Status line of that comment. When more than one GitHub comment carries the same key, ask the analyst before choosing which comment to edit. No keyed comment means this pass is a first review. One or more keyed comments means this pass is a follow-up. A review that has no pull request is a first review. The report states which of the two this pass is. Each pass starts by reading those comments, so a later pass on the same pull request is a follow-up.

Run the lenses in parallel. When a manual is required and the chat does not state the pointer, obtain it as the z390 skill describes before starting the Lens 5 completeness child. A value z390-config returns, including a default, puts the pointer in the chat, and that child is not held for a missing pointer. When the book is not yet known, one step starts lenses 1, 2, 3, 4, and 6, the Lens 5 four-look search child, and the Lens 5 copy child, and holds the completeness child. That hold does not hold the copy child or `z390-diff-prep`. When the book is known, that step also starts the completeness child. In that same step the parent starts `z390-diff-prep` on the diff already given to completeness, from the clone root. The scripts are `scripts/z390-diff-prep.sh` and `scripts/z390-diff-prep.ps1`, in the directory that contains this skill. The start rule is the one stated above for `z390-findings-manager`. The over-engineering child is not in that step. It starts when the copy child has returned and the script stdout is available. The parent does not wait for lenses 1, 2, 3, 4, or 6, the four-look search child, or completeness. Another child of that step may still be running. Its prompt carries the copied-routine result from the copy child, a path and a line or none, and nothing else from that child. It does not carry the diff. The parent pastes the script's stdout. When the stdout is empty, the parent pastes none.

The parent merges their findings. A subagent does not see the parent conversation. The parent pastes into every child prompt the child General rules named below, the scope limit for that child, that child's own text, the finding rules, and the z390-skill sections named for that child. The parent reads `.agents/skills/z390/SKILL.md` and pastes the current text of each named section. The child does not read the skill files. Completeness, the four-look search child, the copy child, and lenses 1, 2, 3, 4, and 6 also receive the change under review. Over-engineering does not. The parent pastes the `z390-diff-prep` stdout for over-engineering. When the stdout is empty, the parent pastes none. The prompt tells the child to return findings, stops, and notes. Command output is not part of the return. The parent does not paste command output into another child. Completeness and over-engineering are told not to search the repo. Over-engineering is told not to read the diff and not to run git. The four-look search child is told not to run a query outside its four looks. The copy child is told its one look and not to run a query outside that look. On a follow-up the prompt carries only the keyed findings that child judges: key, current status, severity, abstract, and text. When it is unclear which child owns a finding, the parent decides. When the parent cannot decide, the parent asks the analyst. The parent does not collapse findings from different lenses into one, and does not collapse a finding from one Lens 5 child into a finding from another. A subagent that cannot judge a case without a manual reports that case as a stop for the parent, naming the book and the case. It does not ask the analyst.

Child General rules, pasted into every child prompt:

Do not guess, do not assume, do not invent. A stop returns to the parent. The child does not ask the analyst. Stay inside the change at hand, except for the searches this skill names for the four-look search child and the copy child. Do not modify the product tree under review. A case that needs an IBM manual is a stop that names the book and the case. Read the material in this prompt. Return findings, stops, and notes. Do not assign a key.

The parent pastes each named section in full, including its heading.

- Lens 1: Maintenance logs
- Lens 2: Terminology; Java comments; Routine comments
- Lens 3: Terminology; Diagnostics; zVSAM; Documentation
- Lens 4: Instruction and assembler definitions; Return codes; Diagnostics; Opcode tables; Automated regression testing (Groovy); zCobol compile; Saved results; Execution options
- Lens 5 completeness: Instruction and assembler definitions; Complete instruction support; Opcode tables; Build procedure; Script conventions (`.BAT` and bash); Diagnostics; Return codes; Directory options; zCobol compile
- Lens 5 over-engineering: Over-engineering; Routine comments
- Lens 5 four-look search: Automated regression testing (Groovy)
- Lens 5 copy: Routine comments
- Lens 6: Terminology

One pass. A child reads the material in its prompt. It runs a test only when that test is already part of the change and reading it cannot decide the result, and it runs that test once. A run that fails to start, or that returns nothing useful, is a stop for that case. The child does not rewrite the command, and it does not build a second harness.

If completeness returns cases it cannot judge without a manual, stop. Obtain the book as the z390 skill describes. Run completeness again with that copy. Do not repeat the other lenses, the four-look search child, the copy child, or over-engineering unless the book changes a rule they use. Do not assign keys and do not ask to publish until that second run returns, or the analyst has left the cases open.

Order the findings of this review in descending order of severity; not by lens. There is no per-lens meets or does-not-meet line, and no need to report in lens order. Severity order is Must-fix, then Suggestion, then Nit. Within one severity, sort by lens number. A finding does not report its lens number. A lens that returns no findings adds nothing. The ordering is per review. An existing finding from a prior review keeps its key and is not reordered. When every lens returns none, a first review says there are no findings. A follow-up reports each previously Open finding, and each Resolved finding that stands again, in key order, and then the new findings of this review in severity order.

Do not comment on unchanged code except in the Lens 5 four-look search child and the Lens 5 copy child. Those two children do so only for the searches this skill names.

Every finding is preceded by a short abstract. The abstract states the nature of the finding and its context, so that the remaining technical text is intelligible to the human reader.

Every finding has a severity: Must-fix, Suggestion, or Nit. A finding that breaks a hard constraint stated in this skill is a Must-fix. Any other finding is a Suggestion or a Nit. The reviewer chooses between those two from the context. A comparable issue that has no issue filed is a Suggestion only.

Every finding has a key and a status. The key is the letter F and a positive decimal number, with no leading zero. The key is not an issue number. The status is Open or Resolved. A subagent does not assign a key. The key precedes the abstract.

On a first review the parent assigns the keys after sorting the findings and before reporting them to the chat. The first finding is F1 and the rest follow in that sorted order. Each finding's status is Open.

On a follow-up the lenses evaluate each Open finding and each Resolved finding with the change under review. A Lens 5 child answers a keyed finding when that finding is the kind that child judges. When it is doubtful which child owns a finding, that child stops for the parent. A subagent reports a new finding apart from its answer on each of those findings. After that evaluation, report the previously Open findings in key order. For each one, report its key and whether it has been resolved. The parent marks a finding Resolved only when the evaluation shows it no longer stands. A finding that still stands stays Open and keeps its key. Silence is not a resolution. A Resolved finding that the evaluation shows stands again keeps its key, and its status reverts to Open. Silence does not reopen it. Report that finding with the previously Open findings, in key order. When the lenses disagree, or the result is unclear, ask the analyst before changing a status. A follow-up may extend any finding. Report the extension in the chat. The published edit appends the extension to that finding's GitHub comment. The finding text from prior rounds stays as it stands. A new finding is one this evaluation finds and that matches no existing key. List the new findings of this review after those existing findings, in severity order. That order does not move a finding that already has a key. The parent assigns their keys starting at one greater than the highest key number the script returned, in that same order. A key already on the pull request, Open or Resolved, is not assigned again. When it is unclear whether a result is an existing finding, ask the analyst before assigning a new key or changing a status.

The publish turn's visible message contains the full report. Every finding in that message has its key, status, severity, abstract, and text. A yes/no form may carry the publish question. The form does not replace the report. If that text is not in the message, the question is not sent. Ask that question only when the review has a pull request and this pass would create a GitHub comment or edit one. The message asks one question, the publish question. It names the pull request, the keys to create, and the existing keys whose GitHub comment would be edited. It is asked only when every case that needs a manual has been judged, or the report states that those cases were left open. The manual question is never in the publish message, and never in the message that follows a Yes. If the analyst replies Yes, run the update step. Create no comment, and edit no comment, before the reply. Otherwise stop. The message that follows a Yes confirms the comments created and the comments edited.

The update step writes each finding comment to the pull request by running the findings manager the start rule names. No other means are allowed. The PowerShell script is the form of this step when `version.txt` ends with CRLF, not another means. A direct `gh` comment command, a bare PATCH, the GitHub API, or any improvised client does not complete the step. A create runs it with `--repo owner/repo --pr NUMBER --body-file PATH`. An edit runs it with `--repo owner/repo --comment-id ID --body-file PATH`. The body file is the full comment text, read as UTF-8. On success the script prints the comment URL. When the script cannot be started, or the script exits non-zero, the update step has failed. Report the diagnosis and stop. Do not complete the update by another route. A stop mid-batch leaves earlier comments as they were sent. The diagnosis names the comment that failed and the comments already sent in that Yes. Retry a failed update only when the analyst explicitly asks for a retry, and then only by running this same step again.

Create one comment per new finding by running the findings manager the start rule names, in key order. The comment begins with the key and the status. The first line is `Key: ` followed by the key. The second line is `Status: ` followed by `Open` or `Resolved`. The severity, the abstract, and the finding text follow. A new finding's status is Open.

A follow-up updates a finding by editing that finding's GitHub comment in place. The comment id is the id the script returned for that comment. The submitted body carries the prior text through unchanged: the Key line stays, the Status line is the status after this pass, and the finding text from prior rounds stays as written. The evaluation, and any further paragraph this pass adds, is appended after that text. When the status is unchanged and this pass adds no paragraph, that GitHub comment stays as it stands.

## Lens 1: Defect registration

The PR must refer to one or more issues.

- Any issues referred to must be assigned to the programmer submitting the PR.
- The PR must be assigned to the programmer submitting the PR.
- Any linked issues must describe the problem or symptom being addressed, or the missing functionality being added. Missing functionality is not a defect. It is still a valid reason for an issue and a pull request. The linked issue text must give the completeness child enough of a handle to determine whether each change is covered by text in one of those issues.

A change records its maintenance log as the z390 skill describes, for a new file and for an existing file. A missing log line, or a missing issue mark on a changed line of an existing file, fails this lens. A script, including groovy, does not record a maintenance log. A missing change log on a script does not fail this lens.

## Lens 2: Programmer and maintenance documentation

All changed code must be adequately provisioned with maintenance documentation.

Most variables currently have no meaningful Javadoc comment. A Java variable that is used or touched in the change has its Javadoc added or edited so that it follows the comment rule in the z390 skill.

The build runs the linter configured by `src/checkstyle.xml`. This lens does not repeat that check.

A Java comment follows the Java comments rule in the z390 skill. A comment that breaks it fails this lens.

A comment the change adds or edits follows the comment rule in the z390 skill. A comment that is incomplete, incorrect, or out of date, or that does not match the code it documents, fails this lens. A comment the change does not touch does not fail for this rule.

A new or changed routine that lacks the header comment in the z390 skill fails this lens. A routine is the unit that skill defines, including a trap and a try construct when that skill counts the construct as a routine. A new or changed block in a large routine that lacks the leading comment fails this lens. A new or changed data area that lacks the header stating the function of the data fails this lens. A new or changed script variable that has no comment at its declaration and none in the header of the routine where it is used fails this lens. A routine, a block, a data area, or a script variable the change does not touch does not fail for this rule. A groovy routine is judged as a script. A Javadoc header on groovy, or a maintenance log on groovy, fails this lens.

A changed line that contains a word the Terminology section sets aside fails this lens. That includes a line the change adds, and a line the change edits and leaves the word on. A set-aside word on a line the change does not touch is left as it stands.

## Lens 3: Documentation in the doc folder

Any change that changes described behaviour must be accompanied by a corresponding update of the documentation in the `doc` folder of the repo. Lagging or otherwise incorrect documentation is not acceptable.

A new or moved page must be linked from the existing manual and from the site navigation. A newly published Javadoc root must have a site-menu entry. A path in that navigation must match the case of the directory it names.

The page to update is the one the z390 skill's Documentation section names for that area. Doc prose follows `doc/contributing/contribute_docs.md`. A product name uses a lowercase `z` and capitalized `COBOL`, `VSAM`, `CICS`, or `SORT`. A tool or script name is lowercase.

A changed line in the doc folder that contains a word the Terminology section sets aside fails this lens. That includes a line the change adds, and a line the change edits and leaves the word on. A set-aside word on a line the change does not touch is left as it stands.

A Java message the change adds, changes, or removes is recorded as the z390 skill describes. A change that leaves the inventory behind fails this lens. User documentation of the `zvsam` option follows the z390 skill. A page that breaks that rule fails this lens.

## Lens 4: Regression testing

There must be a test case proving the defect (before the code is changed) and proving the fix (after the code has been changed). The test case must be added to the groovy, bat, and bash frameworks. The test case must be set up to cause the test to fail if a regression ever occurs.

A zCICS test, including a sequential-terminal test, belongs in the groovy, bat, and bash frameworks. How a sequential terminal runs is in `doc/contributing/contribute_cics.md` and `doc/contributing/cics_regression_testing.md`. A zCICS test that is absent from one of the three frameworks fails this lens.

The groovy test must show which case failed. When the defect is reported by a message, the test must check that message text. When the defect shows up in an output file, the test must compare that file with a reference file, as the z390 skill defines a saved result. A test that checks only the return code fails this lens in those cases. A compare that treats a line the z390 skill excludes from the result as part of the result fails it too. Judge this on the groovy test only.

In each of the groovy, bat, and bash frameworks, a test that validates a warning or an error follows the z390 skill. A test that breaks that rule fails this lens.

A bash runner under `set -e` accepts an expected status as the z390 skill describes. A runner that lets `set -e` abort on that status fails this lens. The form's acceptance of a clean return is the limit the z390 skill records, and a review leaves that limit as it stands.

A groovy test that needs a later stage after a warning reckons with the temporary helper stop the z390 skill records. A test that expects a code other than the one that stop records fails this lens.

A test of a message the change adds or changes expects the return code the z390 skill pairs with that message's severity letter.

A groovy path follows the path rule in the z390 skill. A path that breaks it fails this lens. Judge this on the groovy test.

A zCobol test uses the compile the z390 skill names. A test that omits that compile, or that replaces a directory the compile set, fails this lens. Judge the option list on the groovy test.

A test of an instruction checks the result the z390 skill states for that instruction. A test that breaks that rule fails this lens.

A test of a privileged instruction or a special-operation exception expects the abend the z390 skill names for that case. A test that expects another code fails this lens.

A change to an opcode table follows the opcode-table rules in the z390 skill. A supported `optable` or `machine` value with no case in that collection fails this lens. Dropping `zopcheck` from the instruction suite fails this lens. Judge the presence of the case on the groovy collection.

A test that depends on uninitialized storage, a test that loads above the 16MB line, and a high-load run follow the execution options in the z390 skill. A test that breaks one of those rules fails this lens. An existing test the change does not touch is left as it stands.

A test of a character constant or a built-in character function checks the character result the z390 skill names. A test that checks another result fails this lens.

An added file under `.agents` fails this lens when it is fixture data and the appropriate `fixtures.txt` could hold it as a section. The appropriate `fixtures.txt` is the one in the checks directory that data belongs to. A file the z390 skill keeps separate does not fail this lens.

An LLM-suite case follows the keep-and-drop rule in the z390 skill. A leftover case whose condition a normal situation can no longer reach fails this lens. A new case whose only purpose is development of the skills, the scripts, or the files that go with them fails this lens. A fixture section or separate fixture file that no remaining case names fails this lens. When it is doubtful whether a case is still needed, stop for the parent. The parent asks the analyst.

## Lens 5: Correctness and completeness

The change should fix the issue adequately, without over-engineering, and without adding unneeded complexity.

Lens 5 is four children: completeness, over-engineering, the four looks, and the copy look. The parent merges their findings as one lens.

### Completeness

This child reads the diff and the pasted excerpt. It does not read the skill file. It does not search the repo.

Every part of the change must be called for by an issue the PR refers to. The linked issue text is the handle for that judgment. A part the linked issue does not call for fails this lens. A missing issue number on the PR, the change log, or a changed line in an existing file is left to Lens 1.

A behavior the change adds or alters is sound when its result matches the rule that governs it. The rule is the Principles of Operation, the HLASM Language Reference, or the result the z390 skill names for that case. When that rule is read from an IBM manual, the child names the behavior it cannot judge and the book that governs it. The parent treats that report as the stop in the General section. Judge each changed behavior once. The cases are the operand forms and the contexts that appear in the changed lines. A form or a context the change does not add or alter is left as it stands. Where that behavior has a range, a count, or an absent case, also judge the first, the last, none, and more than one, by reading the changed code. A wrong result fails this lens. One of those four that the change can reach and does not handle fails this lens. Where the same changed behavior is implemented in more than one place in the diff, a fix that handles those places differently fails this lens. The test that covers the behavior belongs to Lens 4. This child reads that test.

An instruction change follows the instruction-result rules in the z390 skill. A result that breaks those rules fails this lens. An operation z390 does not fully implement follows the interruption rule in the z390 skill. A code or a test that names another interruption fails this lens.

A privileged instruction follows the privileged-operation rule in the z390 skill. A new case that leaves the default interruption, or that raises the special-operation exception instead, fails this lens.

A special-operation exception follows the rule in the z390 skill. The manual is the local copy the General section tells the parent to obtain before the pass closes. A new case that leaves the default interruption, or that raises another code, fails this lens. An existing case the change does not touch is left as it stands.

A change to a character constant or a built-in character function is reviewed against the character-data rule in the z390 skill. A conversion that breaks that rule fails this lens.

When the change touches the build, the release trigger, or the contents of a distribution, check it against the build and release rules in the z390 skill. Fail a change that moves the distribution further from being rebuildable on its own. Leave the unfinished parts as they stand when the change does not touch them. Do not require a file the z390 skill says the repository does not keep.

A change must not add a personal scratch file.

A changed `.BAT` file, bash script, text file, or EBCDIC-encoded file must follow the script and file conventions in the z390 skill where the change adds or alters that behavior. This lens does not repeat the two checks `bash/checktextfiles` and `bat/CheckTextFiles.PS1` report: a byte below `0x20` other than CR, LF, HT, VT, FF, DC1, and EM, and a missing final CR, LF, or CRLF. A BOM, a byte at or above `0x80`, an EBCDIC name, and the other conventions in that section stay with this lens. An existing departure from those conventions on a line the change does not touch is left as it stands. When the change adds a file, renames it, or changes its encoding, an EBCDIC-encoded file that breaks the file-name convention fails this lens. A new or renamed file must use the upper or lower case the repository already uses for that kind of file.

When code the change adds or alters hits an error, follow the diagnostic convention in the z390 skill. A message or a missing message that breaks that convention fails this lens. An existing message the change does not touch is left as it stands.

A change to assembler code, a macro, a COBOL program, or a script follows the return-code convention in the z390 skill where the change adds or alters that behavior. A change that breaks that convention fails this lens. An existing departure from that convention on a line the change does not touch is left as it stands. Macro expansion after an `MNOTE` follows the z390 skill. A change that breaks that rule fails this lens. Leaving the temporary helper stop where the z390 skill records it meets this lens. Copying that stop into another helper fails this lens. A change that makes one of those helpers continue on 4 follows the return-code convention.

A change to `cblc`, `cblcl`, or `cblclg` keeps the zCobol compile the z390 skill names. A directory option that breaks the z390 skill's directory-option rule fails this lens. An existing difference the change does not touch is left as it stands.

### Over-engineering

This child reads the pasted excerpt, the copied-routine result, and the `z390-diff-prep` stdout the parent pasted. It does not read the diff. It does not run git. It does not read the skill file. It does not search the repo.

A new function, method, or routine follows the over-engineering rule in the z390 skill. That rule includes a theoretical transitional state, a separate path for each error when one catch-all meets the request, and a routine too small to be structure. When it is due to ask whether a distinct error text, or a remaining net around another handler, is a separate path, stop for the parent. The parent asks the analyst. Do not choose. A routine whose own comment says it has been vetted is already decided. A later pass leaves that routine as it stands. For each new routine this child receives one candidate from the copy child: a path and a line, or none. The copy child's match is that candidate for the new routine it names. For every other new routine the candidate is none. A clear clone, where a parameter produces the same effect and does not make the logic convoluted, fails this lens. Name the candidate and its path. A clear pile of parameters that makes the logic convoluted fails this lens. When it is doubtful which form is the clear one, stop for the parent. The parent asks the analyst. Do not fail that case as a clone, and do not choose. The first, the last, none, and more than one are judged by the completeness child.

### Searches

This child does not read the skill file. Each look below is one query, except the caller look, which also runs the global and shared-record search named below. Report the first match, with path and line, or report none. Do not open a match into a further review. Do not run a query outside these four looks.

The branch point is the merge-base of the base branch and the change under review. The later commits are the commits on the base branch that are not ancestors of that merge-base. Look only at those later commits, and only in a file this change edits. Compare that file as this change leaves it with the same file on the base branch. This look fails when the change drops or overwrites a line that one of those later commits added or altered, including documentation and version text. A file this change does not edit is outside this look. A commit that is already an ancestor of the merge-base is outside this look. Report the first such line, with the path, the line, and the later commit.

Look for a test the change adds that duplicates a test already in the groovy collection. Two tests are duplicates when they exercise the same condition, the same inputs, or the same expected result, including when their source text differs. Name the existing test and its path.

The search must be limited to the collection of groovy scripts.

Judge overwriting, deleting, and duplicating of test cases from the groovy collection only. The z390 skill records that the bat and bash collections duplicate that suite.

Search for callers only in program code and scripts. Do not search documentation. Search only when an exposed function, routine, or method has a change to its interface. The interface and the side effects are documented in the routine header. A change that leaves its routine's interface unaltered does not warrant a search for impact on callers. Check the paired script that must stay in step with the changed file. Name the file and the use that is now wrong.

Search for another use of a global variable, or of a record a routine reads, only when the file that holds the change holds program code or a script. Do not search a documentation file. Search that file's content, including its comments. The search runs when a new routine in that file modifies a global variable or reads a record, and when an existing routine in that file changes how it modifies a global variable or changes how it reads a record. Do not search for a use that reads back a record the routine wrote. Name the file and the use that is now wrong.

Check the program for a comparable issue that may have escaped notice. The program is the program code and scripts of the change under review. Report it with a precise source location: path within the repo, file, and line number.

### Copy

This child reads the diff. It does not read the skill file. The look below is one query. Report the first match, with path and line, or report none. Name the new routine that match belongs to. Do not open a match into a further review. Do not run a query outside this look. Do not run the other four looks.

Look for an existing routine a new routine copies. That match is a result for the parent to pass to the over-engineering child. It is not a clone finding.

The search for an existing routine is limited to the changed file that contains the new routine.

## Lens 6: Security

Running a z390 program is trusted. These inputs are untrusted: assembly source, macros, copy members, command-line options, option files, object decks, linker input, environment variables, `.BAT` and bash arguments, a GUAM or terminal session, an `.RT` script, and a TCPIO connection that arrives from the network.

A check applies to code the change adds or alters. An existing behavior the change does not touch is left as it stands. A change that does not add or alter that kind of path meets the check.

### Accepted risks

These behaviors are accepted. A change that leaves one of them as it stands meets this lens. A change that widens one of them fails this lens.

- SVC 34 (`svc_cmd`) starts a host command for a program that is running.
- A DCB or LOAD name may be any path. SVC 40 (`svc_extract`) returns an environment variable.
- A path on `DSNAME` or `DSN` for `PUNCH` and `AREAD` is the case `doc/user_guide/z390/z390_options.md` describes for `SYSPCH` and `SYSDAT`. A `DDNAME` is an environment variable. `get_file_name` and `find_file_name` take a name that contains a separator, or a drive letter, as the path.
- `z390.OPT` is read from `user.dir`. That is the default install directory named in the options page.
- The TCPIO server socket is opened with `new ServerSocket(port)` and listens on every interface.

### Invariants

A change that breaks one of these fails this lens.

- A relocation applied while loading a module stays inside the execution engine.
- `PROTECT` covers the stores that test `tz390.opt_protect`. A new store of guest memory uses that same test.

### Commands

A host command started for a program that is running is the accepted SVC 34 case. Any other command the change builds from untrusted input is passed as an argument array. A file name, an option, or source text placed in one shell string fails this lens. `perl/z390.pl` is that shape: it passes the Java command, the file name, and the options to the shell as one string. The same shape in `Runtime.getRuntime().exec` fails this lens when the change adds or alters that call.

### Paths

A file path the change builds from untrusted input stays inside the directory that input is allowed to name. In a linker script, `NAME` is stored in `tz390.pgm_name` and concatenated into the output path. `ALIAS` is passed to `get_file_name`. A change that lets `NAME`, `ALIAS`, or a new name of that kind write outside the output directory fails this lens. The accepted DCB, LOAD, and `DSNAME` cases stay as they are.

### Bounds

A length, a count, or a size the change takes from untrusted input is checked before the code allocates or reads. A missing upper bound fails this lens.

### Parsers

A quoted macro operand is matched by `parm_pattern` with `([^']|(['][']))*`. `az390.get_bal_line` waits until `bal_line_full` is set. A change that leaves a quoted operand able to end the mz390 thread while az390 stays in that wait fails this lens.

### Availability

A limit the change places on connections, memory, or files taken from untrusted input has a fixed ceiling. The TCPIO accept loop claims a connection slot before `accept` and leaves the loop when no slot is free. A connection thread calls `Thread.yield` while `tcp_conn_msg_ready` stays true, and `tcp_alloc_conn` does not clear that flag. A change that keeps the early claim, the exit from the accept loop, or the yield loop fails this lens.

### Clients

An index or a port the change uses to answer a client is the index or the port of that client. A reusable slot carries a generation, and a reply carries the generation it was issued for. A TCPIO server send names the client by slot index and checks that the slot's port matches. The slot can be freed and given to a later client with no generation. A change that lets a reply for one client be written to a later client in that slot fails this lens.

`tcpio_find_client_port` declares a local `cur_tcp_client_index` and does not update the field. Server receive returns a connection that has a message ready without requiring that connection's port to be the requested port. A change that keeps the local index, or that returns another port's data, fails this lens.

A new listening socket names the local address it binds. Copying the accepted TCPIO bind of every interface onto that new socket fails this lens.

### Supply chain

Every workflow under `.github/workflows` sets `permissions: {}` at workflow level and grants each job only the permissions that job uses. A write-capable token on a job that does not push fails this lens.

An action is pinned to a full commit SHA, or the workflow uses a dependency lockfile that pins every action, including transitive actions. A reusable workflow call is pinned to a full commit SHA. A tag pin fails this lens.

A `run` step receives untrusted event text through an environment variable. Placing `github.event` text inside the script fails this lens. A `pull_request_target` workflow runs the workflow file from the default branch. Checking out the pull-request head and running that tree fails this lens.

A tool or jar the change downloads is checked against a published checksum before it runs. `bash/getcheckstyle` downloads the Checkstyle jar with no checksum, and `bash/bldjar` runs that jar. A download the change adds or alters with no checksum fails this lens.

### Secrets

A token, a password, or a credential used by the build or the tool is kept out of source, trace, a dump of the tool, an `.ERR` or `.LOG` line, and the workflow log. A change that writes one there fails this lens. A dump of a running program remains part of execution.
