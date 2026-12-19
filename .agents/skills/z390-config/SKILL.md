---
name: z390-config
description: >-
  Stores and retrieves one string for a named data item in the JSON file
  beside this skill. Returns a stored default without asking. When the item
  is absent, or stored without a default, asks the caller's question. After
  a fresh value, asks once whether to store it as the default, store it as a
  non-default, or leave it unstored. Use when a caller requests a data item
  from z390-config, or when the user mentions z390-config.
---

# z390-config

## Caller contract

A caller passes a data item name and the question text to ask when this skill must ask. The name is an exact, case-sensitive string. This skill returns one string to the caller, or it stops on an error.

On the request where the analyst answers, that answer is what the caller receives. When that answer is a fresh value, one later question chooses `default`, `non-default`, or `no`. A caller may still confirm a returned default. That confirmation is the caller's own instruction and is outside this skill.

## Store

The store is `z390-config.json` in the directory that contains this skill. A person changes or removes a stored value, or a default, by editing that file. This skill has no dialogue that clears or replaces a default, because a default is returned with no question.

The file is a JSON object:

```json
{
  "items": {
    "item-name": {
      "value": "the stored string",
      "default": false
    }
  }
}
```

One item holds one value. An empty string is a stored value when the item is present.

A retrieval that finds no JSON file handles that as if the file were there and did not specify a value. It reports the item absent and does not create the file.

A store that finds no JSON file creates the empty store `{"items":{}}`, then stores as if that file were already there.

## Dialogue

This skill asks one question, then waits. Silence is not an answer. A Yes answers only the question just asked.

Run `get` for the data item name.

- When `get` reports the item stored and `"default": true`, return that value. Do not ask.
- When `get` reports the item absent, ask the caller's question. The reply is a fresh value.
- When `get` reports the item stored and `"default": false`, ask the caller's question and include the stored value in that question. The question message is the caller's question text, a new line, then `Stored value: ` and the stored value. The shown text is not the answer. A reply equal to the stored value is that looked-up value: return it, leave the file unchanged, and do not ask to store. A reply that is not the stored value is a fresh value.

The value question accepts the reply as the string. Yes and No have no special meaning on that question.

After a fresh value, and only then, ask `Store this value as the default, as a non-default, or not at all?` The answer is `default`, `non-default`, or `no`. A reply other than those three is not an answer; ask that question again.

- **`default`:** write the fresh value with `set --item NAME --default yes`. Return the fresh value.
- **`non-default`:** write the fresh value with `set --item NAME --default no`. Return the fresh value.
- **`no`:** leave the file unchanged. Return the fresh value.

A later `default` or `non-default` replaces that one stored value.

## Scripts

`get` and `set` do not ask questions. The model only asks.

The scripts are `scripts/z390-config.sh` and `scripts/z390-config.ps1`, in the directory that contains this skill. Inspect `version.txt` in the clone. When that line ends with CRLF, run the PowerShell version of the script. When that line ends with LF, run the bash version. When the line ends with neither CRLF nor LF, or `version.txt` cannot be read, fail and do not choose a flavour. Start the PowerShell script with `powershell`, then `pwsh`, using `-NoProfile -File` and no execution-policy override. Start the bash script with `bash`. When the chosen interpreter cannot be started, fail. Do not try the other flavour. A failed script does not imply that the other flavour should be tried. Once the script has started, its result stands. The diagnosis names each start attempt of the chosen flavour and includes the error from each. For PowerShell those attempts are `powershell`, then `pwsh`. For bash the attempt is `bash`.

On a failure to start, or a non-zero exit, report the diagnosis and stop. Do not read or write the JSON by another means.

- `get --item NAME` prints one JSON object on stdout: `{"status":"absent"}` or `{"status":"stored","value":"...","default":true}` or `{"status":"stored","value":"...","default":false}`. Exit 0. A stored non-default value is shown in the question. It is returned to the caller only after the analyst answers.
- `set --item NAME --default yes|no` reads one line from stdin as the value, without the line-end marker, and writes that one item. A CRLF marker includes the CR, so that CR is not stored. Exit 0. When the file is absent, `set` creates the empty store `{"items":{}}`, then writes that one item as if the file were already there. The line is checked before that file is created.
- `--file PATH` selects a different JSON file. A normal call omits it. The file is then `z390-config.json` beside the skill.

Bash arguments are case-sensitive. PowerShell arguments are case-insensitive. Item names stay case-sensitive in both. `tron` and `troff` are PowerShell trace switches. Bash does not implement them.

`get` and `set` follow the one-byte rule in the z390 skill and are stricter than `bash/checktextfiles`. A BOM, a byte at or above `0x80`, a `\u` escape at or above 128, or a disallowed control byte is unsupported. The script names the error on stderr, prefixed with `z390-config:`, exits 8, and does not write. The rejected input is not stored.

Invalid JSON, a `default` that is not a boolean, or an item with no value is an error. The script names the error on stderr, prefixed with `z390-config:`, exits 8, and does not write.
