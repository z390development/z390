---
name: nist
description: >-
  Provides NIST ANSI COBOL 85 test suite context for use with z390 and zCobol:
  the nistcobol85 repository, its forks, and the roles of
  newcob.val, doc, src, z390, and z390alt in that clone. Use when the user
  mentions NIST, nistcobol85, CCVS85, newcob.val, RUNNIST, or the NIST COBOL
  test suite. For the wider z390 assembler ecosystem, use `.agents/skills/z390/SKILL.md`.
---

# NIST COBOL 85 test suite

This file lives in the z390 clone. The NIST repo for use with z390 is https://github.com/z390development/nistcobol85. For z390 assembler, zCobol, clone layout, and build context, use `.agents/skills/z390/SKILL.md`.

`newcob.val`, `doc`, `src`, `z390`, and `z390alt` are directories at the root of the nistcobol85 clone. `src` and `doc` in this z390 clone are different trees. Before reading or changing those directories, follow `.agents/skills/z390/SKILL.md`. Do not look for them in a z390 checkout.

## Contents

These directories are at the root of the nistcobol85 clone the analyst names. Do not look for them in a z390 checkout.

- **newcob.val** - the open-source version originally retrieved. It is a complete archive of all source material, yet contains source material only.
- **doc** - associated documentation, gathered from various places.
- **src** - built by taking the individual source elements from `newcob.val`, then curated by comparing against various other sources. This folder is **the NIST test suite source collection**.
- **z390** - test programs and copy members modified for testing with z390. Most of these source elements were created to mitigate z390 not supporting nested programs. Where `src` contained nested programs, these sources were split so each source element holds one program. To keep `src` intact in its original state, these modifications, specific for use with the zCobol compiler, are kept in that `z390` directory. Some additional artifacts are there, too. Because zCobol is not a full-fledged COBOL compiler, keep track of all errors so a comparison can highlight regressions and improvements. The main scripts for running the test suite are in that directory.
- **z390alt** - a single copy member, used for testing the directed copy feature in COBOL.
