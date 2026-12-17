---
name: z390-config
description: >-
  Stores and retrieves one string for a named data item in the JSON file
  beside this skill. Returns a stored default without asking. When the item
  is absent, or stored without a default, asks the caller's question, then
  asks whether to store the answer and whether that stored answer is the
  default. Use when a caller requests a data item from z390-config, or when
  the user mentions z390-config.
---

# z390-config

## Caller contract

A caller passes a data item name and the question text to ask when this skill must ask. The name is an exact, case-sensitive string. This skill returns one string to the caller, or it stops on an error.

On the request where the analyst answers, that answer is what the caller receives. Storing it, and marking it as the default, are separate later steps. A caller may still confirm a returned default. That confirmation is the caller's own instruction and is outside this skill.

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
- When `get` reports the item absent, ask the caller's question. The reply is the value for this request.
- When `get` reports the item stored and `"default": false`, ask the caller's question and include the stored value in that question. The question message is the caller's question text, a new line, then `Stored value: ` and the stored value. The shown text is not the answer. The reply is the value for this request.

The value question accepts the reply as the string. Yes and No have no special meaning on that question.

Then ask `Store this value?` The answer is Yes or No. A reply other than Yes or No is not an answer; ask that question again.

- **No:** leave the file unchanged. Return the reply.
- **Yes:** ask `Set this value as the default?` The answer is Yes or No. A reply other than Yes or No is not an answer; ask that question again. Write this reply as the one stored value for that item. Yes marks it the default. No stores it with the default unset. Return the reply.

A later Yes to store replaces that one value.

## Scripts

`get` and `set` do not ask questions. The model only asks.

The scripts are `scripts/z390-config.sh` and `scripts/z390-config.ps1`, in the directory that contains this skill. On Windows, start the PowerShell script with `powershell`, then `pwsh`, using `-NoProfile -File` and no execution-policy override. When PowerShell itself cannot be started, start the bash script. On any other system, start the bash script. When bash itself cannot be started, start the PowerShell script with `powershell`, then `pwsh`, using `-NoProfile -File` and no execution-policy override. When both can start, the one named for that system is the one that runs. Once the script has started, its result stands. A failure inside the script does not cause the other flavour to be tried. When neither interpreter can start the script, the step has failed. The diagnosis names both attempts and includes the error from each.

On a failure to start, or a non-zero exit, report the diagnosis and stop. Do not read or write the JSON by another means.

- `get --item NAME` prints one JSON object on stdout: `{"status":"absent"}` or `{"status":"stored","value":"...","default":true}` or `{"status":"stored","value":"...","default":false}`. Exit 0. A stored non-default value is shown in the question. It is returned to the caller only after the analyst answers.
- `set --item NAME --default yes|no` reads one line from stdin as the value, without the line-end marker, and writes that one item. A CRLF marker includes the CR, so that CR is not stored. Exit 0. When the file is absent, `set` creates the empty store `{"items":{}}`, then writes that one item as if the file were already there. The line is checked before that file is created.
- `--file PATH` selects a different JSON file. A normal call omits it. The file is then `z390-config.json` beside the skill.

Bash arguments are case-sensitive. PowerShell arguments are case-insensitive. Item names stay case-sensitive in both. `tron` and `troff` are PowerShell trace switches. Bash does not implement them.

`get` and `set` follow the one-byte rule in the z390 skill and are stricter than `bash/checktextfiles`. A BOM, a byte at or above `0x80`, a `\u` escape at or above 128, or a disallowed control byte is unsupported. The script names the error on stderr, prefixed with `z390-config:`, exits 8, and does not write. The rejected input is not stored.

Invalid JSON, a `default` that is not a boolean, or an item with no value is an error. The script names the error on stderr, prefixed with `z390-config:`, exits 8, and does not write.
