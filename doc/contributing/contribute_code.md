# Contributing to z390

The following document will provide details on how to contribute to the z390
project. For how to contribute to the documentation, see
[contributing to documentation](contribute_docs.md)

## Setup and build

### Install Java SDK

Make sure you have a Java SDK available to compile the application.

The project has moved to the [Eclipse Temurin Java SDK](https://adoptium.net)
(previously AdoptOpenJDK) for distribution builds.

z390 is using java 21 to build the package but code must support Java 1.8.

To ensure alignment with other developers, use of a Java SDK 21 or greater
is recommended. At a minimum, you will require an SDK of 1.8 or greater,
although this is not recommended.

You can check if this is available by running the following command:

    shell> javac -version
    javac 21.0.0   # you should receive a message like this

### Install git

The z390 source code is maintained in a git repository.

To install git on your system, go to https://git-scm.com/downloads
to download the appropriate version for your system.

You can find a quick reference for some frequently used git commands
the bottom of this document.

### Install gh

gh is the GitHub command-line tool. It is not strictly required.
Many LLMs use it to work with GitHub.
If you plan to use AI to inspect or modify z390 code, install gh.

Install instructions for every system are at <https://cli.github.com/>.
The steps below are the ones the GitHub CLI project recommends.

On Windows, WinGet is the usual method:

```
winget install --id GitHub.cli --source winget
```

The installer changes PATH. Open a new terminal window before you run gh.
You can also download the Windows installer from <https://cli.github.com/>.

On macOS, Homebrew is the usual method:

```
brew install gh
```

On Debian, Ubuntu, and WSL, install from the signed package repository
published by the GitHub CLI project:

```bash
(type -p wget >/dev/null || (sudo apt update && sudo apt install wget -y)) \
    && sudo mkdir -p -m 755 /etc/apt/keyrings \
    && out=$(mktemp) && wget -nv -O$out https://cli.github.com/packages/githubcli-archive-keyring.gpg \
    && cat $out | sudo tee /etc/apt/keyrings/githubcli-archive-keyring.gpg > /dev/null \
    && sudo chmod go+r /etc/apt/keyrings/githubcli-archive-keyring.gpg \
    && sudo mkdir -p -m 755 /etc/apt/sources.list.d \
    && echo "deb [arch=$(dpkg --print-architecture) signed-by=/etc/apt/keyrings/githubcli-archive-keyring.gpg] https://cli.github.com/packages stable main" | sudo tee /etc/apt/sources.list.d/github-cli.list > /dev/null \
    && sudo apt update \
    && sudo apt install gh -y
```

That command is the one published for Debian and Ubuntu.
The current commands, and the commands for other Linux distributions,
are at <https://github.com/cli/cli/blob/trunk/docs/install_linux.md>.

After gh is installed, sign in with a GitHub account.
This step is the same on every system:

```
gh auth login
```

Choose GitHub.com, HTTPS, and login with a web browser.
The command prints a one-time code and opens a browser page. Paste the code there.
When it asks whether to authenticate Git with your GitHub credentials, answer yes,
so that git push and git pull use the same login.

Check that the install and the login worked:

```
gh --version
gh auth status
```

### Install lfs

LFS is a git feature for Large File Support. z390 uses lfs for storing
binary files (e.g. jpg, png) without bloating the repository itself.

The installation depends on your host operating system.

For Linux:
```
sudo apt update
sudo apt install git-lfs
git lfs install
cd /mnt/c/z390dev/wrk_rt
git lfs pull
```

On Windows:
1. Download the Windows installer from https://git-lfs.com (or the GitHub releases page).
2. Run the installer.
3. issue:
```
git lfs install
git lfs pull
```

### Clone the code

Start with a clone of the main repository.

    shell> git clone https://github.com/z390development/z390.git
    shell> cd z390

Once you are ready to submit changes, you will need a fork of the z390
repository. See <https://docs.github.com/en/get-started/quickstart/fork-a-repo>
for more details.

### Build the code

=== "Windows"

    `bat> BUILD.BAT [*All]`

=== "MacOS/Unix"

    `bash> ./build.sh ['*All']`

If the job successfully runs, it means you are ready to start development.

This build procedure invokes the standard regression test script.
Adding the `*All` parameter includes the optional tests.
To run that full build and the optional tests on GitHub Actions without changing `version.txt`,
push a branch named `build/**`. See [Full build on GitHub](#full-build-on-github).

Build and regression testing both can take quite some time.
Luckily, you do not need to do this very often.

### Update the code

#### Code Style

The project has not adopted any specific code style. The best guidance that can be
provided is to follow the existing style of code that already exists.

#### Javadocs

For Java code, ensure that any changes add or update the Javadocs comments
so that the generated Javadocs are maintained.

### Rebuild the JAR

You can just recompile the JAR without running the full build job by running
the bldjar script.

=== "Windows"

    `bat> bat\BLDJAR.BAT`

=== "MacOS/Unix"

    `bash> bash/bldjar`

The published Java API documentation is available on GitHub Pages at
[JavaDocs](../javadoc/index.html).

## Test the jar

gradle info: https://docs.gradle.org/current/userguide/userguide.html

in z390, to access and use the gradle commands, you first have to
make the z390test subdirectory your current or working directory.

The test scripts are in subdirectory z390test\src\test\groovy\org\z390\test

### Quick reference with some gradle commands

| Action                                    | Command                          |
|-------------------------------------------|----------------------------------|
| get a list of gradlew command options     | `gradlew --help`                 |
| force a test run                          | `gradlew test --rerun`           |
| run a specific test/testset               | `gradlew test --tests 'pattern'` |
| run all zCobol tests                      | `gradlew test --tests '*cbl*'`   |
| run full test suite (Standard+Optional)   | `gradlew test -PtestMode=full`   |
| stop test after failure                   | `gradlew test --fail-fast`       |

Options from the above examples can be combined on a single command
to tailor a test run to your specific needs.

## Proposing new functionality

Enhancements are welcome, but be aware that you are stepping into
an existing and well established project.

Before you spend time on an enhancement, we __strongly__ suggest
that you first discuss your proposal with the core team and get their
buy-in before progressing.

The best place to have these discussions is on the
[z390 developer Google group](https://groups.google.com/g/z390development).

Once you get approval from the group, you can work on your change via the
standard GitHub pull request model.

## Submitting changes

Changes can be submitted to the project by creating a pull request on the
[z390 project repository](https://github.com/z390development/z390).

## Creating a new release

The z390 project uses a file-based versioning system with git tags. Version
numbers follow [Semantic Versioning](https://semver.org/spec/v2.0.0.html) principles.

### Version management

To create a new release:

1. Create a release branch from main:
   ```bash
   git checkout -b release/v1.2.3 main
   ```

2. Update the version using the `bash/bumpver` utility:
   ```bash
   # Bump patch version (1.0.0 -> 1.0.1)
   bash/bumpver patch -m "Fix bug in xyz"

   # Bump minor version (1.0.1 -> 1.1.0)
   bash/bumpver minor -m "Add new feature xyz"

   # Bump major version (1.1.0 -> 2.0.0)
   bash/bumpver major -m "Breaking change xyz"
   ```

   The bumpver utility will:
   1. Update the version in version.txt
   2. Create a git commit with your message

3. Push your branch and create a pull request:
   ```bash
   git push -u origin release/v1.2.3
   ```

### Automated Release Process

When a pull request containing changes to version.txt is merged to main,
the GitHub Actions workflow will automatically:

1. Build the z390 distribution with `*All` parameter
2. Run the full test suite (no exceptions, nothing is skipped)
3. Create a git tag for the version
4. Create a GitHub release using the version from version.txt
5. Attach the distribution zip file to the release

### Full build on GitHub

A change to `version.txt` makes GitHub Actions run the full build:
`bash/blddist '*All'`, then the test suite with `-PtestMode=full`.

The same full build runs for a branch whose name matches `build/**`.
Push a branch whose name starts with `build/` to your fork,
for example `build/cics-fix`, or open a pull request from that branch.
The name `build` alone does not match. A name with further slashes, such as `build/cics/maps`, does match.

This is the same kind of branch-name trigger as the documentation preview branches
in [Preview on a fork](contribute_docs.md#preview-on-a-fork).
A `build/**` run uploads the distribution artifact.
It does not create a git tag or a GitHub release.
After the pull request merges, the push to `main` sees the branch name `main`, so a full build on `main` still depends on a change to `version.txt`.

## Useful technical details

The following section is to provide some technical background for new developers.

### Project structure

The following directories are the core directories for the z390 project

Directory     | Description
--------------|------------
src           | Java source for z390 JAR
bat           | Windows bat scripts for running z390 tools
bash          | *nix bash shell scripts for running z390 tools
demo          | Demo assembler programs
tests         | Tests for z/Arch instructions
zopcheck      | Comprehensive instruction check
mac           | Primary maclib folder for z390
doc+doc_overrides | z390 Markdown documentation
.github       | Scripts and config for GitHub build actions

The following directories provide additional features using the z390 toolkit.

Directory     | Description
--------------|------------
zcobol        | zCOBOL support
cics          | zCICS source, tests and demos
structuredmacros | Alternative Structured Programming Macros from Daniel H. Snyder
sort          | Sort utility
zpar          | Generate program execution traces

The following directories provide tests and demos for various features
available in z390.

Directory     | Description
--------------|------------
assist        | ASSIST instruction support
barcode       | sample program
bsam          | BSAM sequential file support
guam          | Graphic User Access method support
linklib       | ???
mfacc         | Mainframe assembler coding contest
mvs           | IBM MVS 3.8j sys1.maclib macros
perl          | (Deprecated) Scipts to run Win BAT files on \*nix. Use bash
qsam          | QSAM sequential file support
rt            | Various regression tests for z390
soa           | Service Orientated Architecture (SOA) and TCP/IP support
vsam1         | VSAM file support (version 1)
vsam2         | VSAM file support (version 2)
vse           | VSE OS support

### Compatibility macros

z390 includes a number of macros that are interface compatible with those
provided by mainframe operating systems.

The internal operation of the macros is different from a real mainframe.
For example, the SVC instructions used by z390 are not the same as SVC
calls used by z/OS.

This means, if you want to write programs that will work on a real mainframe
then you need to use the supplied macros to perform the OS based actions.
You cannot write programs that use SVC commands as they are not the same.

### Structured macro extensions

z390 extends the standard HLASM syntax with additional keywords that allow you
to write structured macro code.

See [Structured Macro Extensions](../user_guide/z390/structured_macro.md) for more details.

This makes writing macros easier but structured macros are NOT compatible
with HLASM.

Structured macro extensions are used extensively in the codebase which means
moving between the mainframe and z390 has some challenges.

The project is looking at how to make this transition easier as it understands
z390 users come here because they want to write and run HLASM programs and
macros.

### License

By contributing to the z390 project, you agree to assign all copyright
to z390 Assembler LLC.

This allows the project to operate and change without the consultation
of all copyright holders. This has not presented itself as an issue to
date but could be an issue in the future.

If you don't agree to this condition, you are free to fork the project
and create your own version under the GNU 2 license conditions.

The following preamble should be applied to all programs

    z390 - Mainframe assembler emulator and run-time engine
    Copyright (C) 20xx z390 Assembler LLC

    This file is part of z390.
    z390 is free software; you can redistribute it and/or modify
    it under the terms of the GNU General Public License as published by
    the Free Software Foundation; either version 2 of the License, or
    (at your option) any later version.

    z390 is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
    GNU General Public License for more details.

    You should have received a copy of the GNU General Public License along
    with this program; if not, see <https://www.gnu.org/licenses/>.

#### ASM macro template

```hlasm
         MACRO
.**********************************************************************
.* z390 - Mainframe assembler emulator and run-time engine
.* Copyright (C) 20xx z390 Assembler LLC
.*
.* This file is part of z390.
.*
.* z390 is free software; you can redistribute it and/or modify
.* it under the terms of the GNU General Public License as published by
.* the Free Software Foundation; either version 2 of the License, or
.* (at your option) any later version.
.* z390 is distributed in the hope that it will be useful,
.* but WITHOUT ANY WARRANTY; without even the implied warranty of
.* MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
.* GNU General Public License for more details.
.*
.* You should have received a copy of the GNU General Public License
.* along with this program; if not, see https://www.gnu.org/licenses.
.**********************************************************************
.* dd/mm/yy change details
.*          that go over a line
.* 04/19/08 RPI 833 add SETC quotes for HLASM compatibility
.**********************************************************************
.* Macro documentation goes here
.**********************************************************************

```

#### Quick reference with some git commands

git info: https://git-scm.com
git documentation:https://git-scm.com/doc

| Action                                    | Command                                                        |
|-------------------------------------------|----------------------------------------------------------------|
| get list of available commands            | `git help`                                                     |
| get syntax details for a git command      | `git help <command>`                                           |
| create local clone of git repo            | `git clone <url\> <subdir>`                                    |
| review status of current branch           | `git status`                                                   |
| get list of all defined branches          | `git branch -v --all`                                          |
| prepare commit                            | `git add .`                                                    |
| set script executable                     | `git add --chmod=+x path/to/your-script.sh`                    |
| commit a set of changes                   | `git commit -m"descriptive comments"`                          |
| push changes to your own fork             | `git push`                                                     |
| remove ignored and added files from repo  | `git clean -d -f -X`                                           |
| graphical display of branches             | `git log --graph --oneline --decorate --all`                   |
| -- > when viewing the branches displayed  | `<Enter> to scroll 1 line, <PgDn> to scroll a page, q to quit` |
| go 'back in time' to a specific commit    | `git branch -f <new_branch> [<start-point>]`                   |
|                                           | `git switch <new_branch>`                                      |
