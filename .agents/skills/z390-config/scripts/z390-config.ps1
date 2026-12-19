# Read or write one item in z390-config.json.
# Input is get or set, --item NAME, and for set also --default yes or no.
# set reads one line from stdin as the value. --file PATH selects the store.
# When --file is omitted the store is z390-config.json beside this skill.
# tron and troff turn tracing on and off. Switches are case-insensitive.
# Output for get is one JSON line on stdout, status stored or absent, and
# exit 0. set writes the store and exits 0 with no stdout. A bad argument
# or a bad store writes z390-config: on stderr and exits 8.
# An unexpected failure writes z390-config: unexpected failure and the line number, and exits 8.
# It reads and writes the store file. set creates the store when it is
# absent. It does not change the caller's directory.
# It checks the arguments, reads the set line, loads the store, then either
# prints the item or replaces it and writes the store.

# ErrorActionPreference stops the script on an error.
$ErrorActionPreference = 'Stop'

# Report an error and stop.
# Input is Message. Output is z390-config: and that text on stderr, and
# exit 8. It has no side effects.
# It writes the line and exits.
function Fail-Run {
    param([string]$Message)
    [Console]::Error.WriteLine("z390-config: $Message")
    exit 8
}

# Report an unexpected failure and stop.
# Input is none. Output is z390-config: unexpected failure and the line
# number on stderr, and exit 8. It has no side effects.
# lineNo is the line where the unexpected failure was raised.
# It writes the line and exits.
trap {
    # lineNo is the line where the unexpected failure was raised.
    $lineNo = $_.InvocationInfo.ScriptLineNumber
    [Console]::Error.WriteLine("z390-config: unexpected failure at line $lineNo")
    exit 8
}

# Write a trace line when tracing is on.
# Input is Message. Output is z390-config: trace and that text on stderr
# when $script:Trace is true, and nothing when it is false. It has no side
# effects.
# It tests the flag and writes the line.
function Trace-Run {
    param([string]$Message)
    if ($script:Trace) {
        [Console]::Error.WriteLine("z390-config: trace $Message")
    }
}

# Compare one argument with a switch name, ignoring case.
# Input is Arg and Name. Output is true when they match, otherwise false.
# It has no side effects.
# It uses an ordinal ignore-case comparison.
function Test-Switch {
    param([string]$Arg, [string]$Name)
    return $Arg.Equals($Name, [System.StringComparison]::OrdinalIgnoreCase)
}

# Escape one string for a JSON string literal.
# Input is Text. Output is the escaped text. It has no side effects.
# Local sb is the builder. Local ch is one character. Local code is its
# code point. Quotes, backslashes, and the usual controls become JSON
# escapes. A control below 32 becomes \u00xx.
function Escape-Json {
    param([string]$Text)
    if ($null -eq $Text) { $Text = '' }
    $sb = New-Object System.Text.StringBuilder
    foreach ($ch in $Text.ToCharArray()) {
        $code = [int]$ch
        switch ($code) {
            34 { [void]$sb.Append('\"') }
            92 { [void]$sb.Append('\\') }
            8  { [void]$sb.Append('\b') }
            12 { [void]$sb.Append('\f') }
            10 { [void]$sb.Append('\n') }
            13 { [void]$sb.Append('\r') }
            9  { [void]$sb.Append('\t') }
            default {
                if ($code -lt 32) {
                    [void]$sb.AppendFormat('\u{0:x4}', $code)
                } else {
                    [void]$sb.Append($ch)
                }
            }
        }
    }
    return $sb.ToString()
}

# True after tron until troff.
$script:Trace = $false
# get or set. item is the requested name. itemSet is true after --item.
# defaultWord is the --default text. defaultSet is true after --default.
# filePath is the store, filled from the skill directory when --file is omitted.
$op = ''
$item = $null
$itemSet = $false
$defaultWord = ''
$defaultSet = $false
$filePath = ''

# The script's arguments, and the index into that list.
$script:ArgList = @($args)
$i = 0
while ($i -lt $script:ArgList.Count) {
    # arg is one script argument.
    $arg = [string]$script:ArgList[$i]
    if (Test-Switch $arg 'tron') {
        $script:Trace = $true
        $i += 1
        continue
    }
    if (Test-Switch $arg 'troff') {
        $script:Trace = $false
        $i += 1
        continue
    }
    if ((Test-Switch $arg 'get') -or (Test-Switch $arg 'set')) {
        if ($op) { Fail-Run "unusable arguments: $arg" }
        if (Test-Switch $arg 'get') { $op = 'get' } else { $op = 'set' }
        $i += 1
        continue
    }
    if (Test-Switch $arg '--item') {
        if (($i + 1) -ge $script:ArgList.Count) { Fail-Run 'unusable arguments: --item needs a value' }
        if ($itemSet) { Fail-Run 'unusable arguments: --item' }
        $item = [string]$script:ArgList[$i + 1]
        $itemSet = $true
        $i += 2
        continue
    }
    if (Test-Switch $arg '--default') {
        if (($i + 1) -ge $script:ArgList.Count) { Fail-Run 'unusable arguments: --default needs a value' }
        if ($defaultSet) { Fail-Run 'unusable arguments: --default' }
        $defaultWord = [string]$script:ArgList[$i + 1]
        $defaultSet = $true
        $i += 2
        continue
    }
    if (Test-Switch $arg '--file') {
        if (($i + 1) -ge $script:ArgList.Count) { Fail-Run 'unusable arguments: --file needs a value' }
        if ($filePath) { Fail-Run 'unusable arguments: --file' }
        $filePath = [string]$script:ArgList[$i + 1]
        $i += 2
        continue
    }
    Fail-Run "unusable arguments: $arg"
}

if (-not $op) { Fail-Run 'unusable arguments: get or set is required' }
if (-not $itemSet) { Fail-Run 'unusable arguments: --item is required' }
if ($op -eq 'get' -and $defaultSet) { Fail-Run 'unusable arguments: --default' }
# True when set was given --default yes.
$defaultYes = $false
if ($op -eq 'set') {
    if (-not $defaultSet) { Fail-Run 'unusable arguments: --default needs yes or no' }
    if ($defaultWord.Equals('yes', [System.StringComparison]::OrdinalIgnoreCase)) {
        $defaultYes = $true
    } elseif ($defaultWord.Equals('no', [System.StringComparison]::OrdinalIgnoreCase)) {
        $defaultYes = $false
    } else {
        Fail-Run 'unusable arguments: --default needs yes or no'
    }
}

if (-not $filePath) {
    # The skill directory, used only to locate the default store.
    $skillDir = Split-Path -Parent $PSScriptRoot
    $filePath = Join-Path $skillDir 'z390-config.json'
}

# Item names, values, and default flags, in the same order.
$names = New-Object System.Collections.Generic.List[string]
$values = New-Object System.Collections.Generic.List[string]
$defaults = New-Object System.Collections.Generic.List[bool]

# Accept a byte that a z390 text file may contain.
# Input is Code. Output is true when the byte is allowed, otherwise false.
# It has no side effects.
# A byte from 32 through 127 is allowed, as are tab, LF, VT, FF, CR, DC1, and EM.
function Test-AllowedByte {
    param([int]$Code)
    if ($Code -ge 32 -and $Code -lt 128) { return $true }
    switch ($Code) {
        9 { return $true }
        10 { return $true }
        11 { return $true }
        12 { return $true }
        13 { return $true }
        17 { return $true }
        25 { return $true }
        default { return $false }
    }
}

# Reject bytes this store does not accept.
# Input is Bytes and Where, an optional location. Output is none. A
# disallowed byte calls Fail-Run, which exits 8. It has no other side
# effects.
# Local b is one byte. An empty input is accepted.
function Assert-RawBytes {
    param([byte[]]$Bytes, [string]$Where)
    if ($null -eq $Bytes) { return }
    foreach ($b in $Bytes) {
        if (-not (Test-AllowedByte ([int]$b))) {
            if ($Where) { Fail-Run "unsupported input in $Where" }
            Fail-Run 'unsupported input'
        }
    }
}

# Parse a store document into the item lists.
# Input is Text, the document, and Path, the path named in errors. Output
# is none. It fills $script:names, $script:values, and $script:defaults.
# It sets the parser cursors $script:jt, $script:jn, $script:ji, and
# $script:jp, and $script:sawItems. Invalid JSON calls Fail-Run, which
# exits 8. It has no other side effects.
# The nested routines read one string, one boolean, one item, and one
# object. The body then requires a root object whose items member is present
# and whose text ends there.
function Assert-JsonText {
    param([string]$Text, [string]$Path)
    $script:jt = $Text
    $script:jn = $Text.Length
    $script:ji = 0
    $script:jp = $Path

    # Return the character at $script:ji, or character 0 at the end.
    # Input is none. It reads the parser cursors. Output is that character.
    # It has no side effects.
    # It returns the character, or character 0 when the index is past the text.
    function JPeek {
        if ($script:ji -ge $script:jn) { return [char]0 }
        return $script:jt[$script:ji]
    }
    # Advance $script:ji past spaces, tabs, and line endings.
    # Input is none. It reads the parser text. Output is none. It updates
    # $script:ji. It has no other side effects.
    # Local c is the current character. It steps while that character is whitespace.
    function JSkip {
        while ($script:ji -lt $script:jn) {
            $c = $script:jt[$script:ji]
            if ($c -eq ' ' -or $c -eq "`t" -or $c -eq "`n" -or $c -eq "`r") {
                $script:ji++
            } else {
                break
            }
        }
    }
    # Read one JSON string.
    # Input is none. $script:ji is at the opening quote. Output is the
    # decoded text. It advances $script:ji past the closing quote. Invalid
    # JSON calls Fail-Run, which exits 8. It has no other side effects.
    # Local sb collects the text. Local c is one character. Local e is an
    # escape. Local hex and code decode one \u escape.
    # It steps past the opening quote, then copies characters and decodes
    # escapes until the closing quote.
    function JReadString {
        $sb = New-Object System.Text.StringBuilder
        # Step past the opening quote. The scan below starts on the first character inside it.
        $script:ji++
        # Copy characters into sb. A closing quote ends the string. An escape is decoded.
        while ($script:ji -lt $script:jn) {
            $c = $script:jt[$script:ji]
            if ($c -eq '"') {
                $script:ji++
                return $sb.ToString()
            }
            if ($c -eq '\') {
                $script:ji++
                if ($script:ji -ge $script:jn) { Fail-Run "invalid JSON in $script:jp" }
                $e = $script:jt[$script:ji]
                if ($e -eq 'u') {
                    if (($script:ji + 4) -ge $script:jn) { Fail-Run "invalid JSON in $script:jp" }
                    $hex = $script:jt.Substring($script:ji + 1, 4)
                    if ($hex -notmatch '^[0-9A-Fa-f]{4}$') { Fail-Run "invalid JSON in $script:jp" }
                    $code = [Convert]::ToInt32($hex, 16)
                    if (-not (Test-AllowedByte $code)) { Fail-Run "unsupported input in $script:jp" }
                    [void]$sb.Append([char]$code)
                    $script:ji += 5
                    continue
                }
                $script:ji++
                if ($e -eq '"') { [void]$sb.Append('"'); continue }
                if ($e -eq '\') { [void]$sb.Append('\'); continue }
                if ($e -eq '/') { [void]$sb.Append('/'); continue }
                if ($e -eq 'b') { Fail-Run "unsupported input in $script:jp" }
                if ($e -eq 'f') { [void]$sb.Append([char]12); continue }
                if ($e -eq 'n') { [void]$sb.Append([char]10); continue }
                if ($e -eq 'r') { [void]$sb.Append([char]13); continue }
                if ($e -eq 't') { [void]$sb.Append([char]9); continue }
                Fail-Run "invalid JSON in $script:jp"
            }
            if (-not (Test-AllowedByte ([int]$c))) { Fail-Run "unsupported input in $script:jp" }
            [void]$sb.Append($c)
            $script:ji++
        }
        Fail-Run "invalid JSON in $script:jp"
    }
    # Read true or false.
    # Input is none. It reads the parser text from $script:ji. Output is
    # the boolean. It advances $script:ji past that word. Any other text
    # calls Fail-Run, which exits 8. It has no other side effects.
    # Local rest is the text still to read. It accepts true or false.
    function JParseBool {
        $rest = $script:jt.Substring($script:ji)
        if ($rest.StartsWith('true')) { $script:ji += 4; return $true }
        if ($rest.StartsWith('false')) { $script:ji += 5; return $false }
        Fail-Run "invalid JSON in $script:jp"
    }
    # Read one item object and append it to the store lists.
    # Input is Name. $script:ji is at the opening brace. Output is none. It
    # appends the name, value, and default flag, and advances $script:ji past
    # the object. A missing value or invalid JSON calls Fail-Run, which
    # exits 8. It has no other side effects.
    # Locals are seen, seenValue, seenDefault, entryValue, entryDefault, key,
    # and c. A missing default is stored as false.
    # It requires an object, reads the value and default members, then stores
    # the item.
    function JParseItem([string]$Name) {
        # Require an object. An immediate closing brace has no value.
        JSkip
        if ((JPeek) -ne '{') { Fail-Run "item $Name has no value" }
        $script:ji++
        $seen = New-Object 'System.Collections.Generic.HashSet[string]'
        $seenValue = $false
        $seenDefault = $false
        $entryValue = ''
        $entryDefault = $false
        JSkip
        if ((JPeek) -eq '}') { Fail-Run "item $Name has no value" }
        # Read each member. value is a string. default is a boolean. A comma continues.
        while ($true) {
            JSkip
            if ((JPeek) -ne '"') { Fail-Run "invalid JSON in $script:jp" }
            $key = JReadString
            if (-not $seen.Add($key)) { Fail-Run "invalid JSON in $script:jp" }
            JSkip
            if ((JPeek) -ne ':') { Fail-Run "invalid JSON in $script:jp" }
            $script:ji++
            JSkip
            $c = JPeek
            if ($key -ceq 'value') {
                if ($seenValue) { Fail-Run "invalid JSON in $script:jp" }
                if ($c -ne '"') { Fail-Run "item $Name value is not a string" }
                $entryValue = JReadString
                $seenValue = $true
            } elseif ($key -ceq 'default') {
                if ($seenDefault) { Fail-Run "invalid JSON in $script:jp" }
                if ($c -ne 't' -and $c -ne 'f') { Fail-Run "item $Name default is not a boolean" }
                $entryDefault = JParseBool
                $seenDefault = $true
            } else {
                Fail-Run "unsupported JSON in ${script:jp}: unexpected member $key"
            }
            JSkip
            $c = JPeek
            if ($c -eq ',') { $script:ji++; continue }
            if ($c -eq '}') { $script:ji++; break }
            Fail-Run "invalid JSON in $script:jp"
        }
        # Require value, treat a missing default as false, and append the item.
        if (-not $seenValue) { Fail-Run "item $Name has no value" }
        $script:names.Add($Name)
        $script:values.Add($entryValue)
        $script:defaults.Add([bool]$entryDefault)
    }
    # Read the members of a root object or an items object.
    # Input is Kind, root or items, and OnMember, the action for one key.
    # $script:ji is at the opening brace. Output is none. It advances
    # $script:ji past the object. Invalid JSON calls Fail-Run, which exits 8.
    # OnMember may set $script:sawItems or append an item. It has no other
    # side effects.
    # Locals are seen, key, and c. An empty object stores nothing.
    # It accepts an empty object, then reads each member, rejects a duplicate
    # key, and calls OnMember for that key.
    function JParseObjectMembers([string]$Kind, [scriptblock]$OnMember) {
        # An empty object ends immediately. Root still has to contain items, which the caller checks.
        $script:ji++
        $seen = New-Object 'System.Collections.Generic.HashSet[string]'
        JSkip
        if ((JPeek) -eq '}') { $script:ji++; return }
        # Read each member. A duplicate key fails. A comma continues.
        while ($true) {
            JSkip
            if ((JPeek) -ne '"') { Fail-Run "invalid JSON in $script:jp" }
            $key = JReadString
            if (-not $seen.Add($key)) {
                if ($Kind -eq 'items') {
                    Fail-Run "invalid JSON in ${script:jp}: duplicate item $key"
                } elseif ($Kind -eq 'root' -and $key -eq 'items') {
                    Fail-Run "invalid JSON in ${script:jp}: duplicate items"
                } else {
                    Fail-Run "invalid JSON in $script:jp"
                }
            }
            JSkip
            if ((JPeek) -ne ':') { Fail-Run "invalid JSON in $script:jp" }
            $script:ji++
            & $OnMember $key
            JSkip
            $c = JPeek
            if ($c -eq ',') { $script:ji++; continue }
            if ($c -eq '}') { $script:ji++; break }
            Fail-Run "invalid JSON in $script:jp"
        }
    }
    # Read a root object or the items object.
    # Input is Kind, root or items. $script:ji is at the opening brace.
    # Output is none. For root it sets $script:sawItems and parses items.
    # For items it appends each item through JParseItem. It advances
    # $script:ji past the object. Invalid JSON calls Fail-Run, which exits 8.
    # It has no other side effects.
    # It reads the members through JParseObjectMembers. Root accepts only
    # items. Items reads each item object.
    function JParseObject([string]$Kind) {
        JParseObjectMembers $Kind {
            param([string]$key)
            # key is one member name.
            if ($Kind -eq 'root') {
                if ($key -cne 'items') {
                    Fail-Run "unsupported JSON in ${script:jp}: unexpected member $key"
                }
                $script:sawItems = $true
                JSkip
                if ((JPeek) -ne '{') { Fail-Run "invalid JSON in ${script:jp}: items is not an object" }
                JParseObject 'items'
            } elseif ($Kind -eq 'items') {
                JParseItem $key
            }
        }
    }
    # Require a root object, parse it, and reject trailing text or a missing items member.
    $script:sawItems = $false
    JSkip
    if ((JPeek) -ne '{') { Fail-Run "invalid JSON in $script:jp" }
    JParseObject 'root'
    JSkip
    if ($script:ji -lt $script:jn) { Fail-Run "invalid JSON in $script:jp" }
    if (-not $script:sawItems) { Fail-Run "invalid JSON in ${script:jp}: items is missing" }
}

# Read one stdin line as bytes, without the line feed.
# Input is stdin. Output is the bytes before the first LF, or before the
# end of the stream. It reads stdin. It has no other side effects.
# Locals are stream, list, and b. A CR before the LF stays in the bytes.
# The caller drops that CR.
function Read-StdinLineBytes {
    $stream = [Console]::OpenStandardInput()
    $list = New-Object System.Collections.Generic.List[byte]
    while ($true) {
        $b = $stream.ReadByte()
        if ($b -lt 0) { break }
        if ($b -eq 10) { break }
        $list.Add([byte]$b)
    }
    return ,$list.ToArray()
}

# Load the store file into the item lists.
# Input is Path. Output is none. It clears and refills $script:names,
# $script:values, and $script:defaults. A path that is a directory, a
# disallowed byte, or invalid JSON calls Fail-Run, which exits 8. It reads
# the file and has no other side effects.
# Locals are itemInfo, bytes, and raw. An absent file is an empty store.
# Otherwise the file is checked and parsed.
function Import-Store {
    param([string]$Path)
    $script:names.Clear()
    $script:values.Clear()
    $script:defaults.Clear()
    # No file means the empty store: the item's value is not specified.
    if (-not (Test-Path -LiteralPath $Path)) {
        return
    }
    # Reject a directory, a disallowed byte, or empty or invalid JSON, then parse the root.
    $itemInfo = Get-Item -LiteralPath $Path -ErrorAction Stop
    if ($itemInfo.PSIsContainer) { Fail-Run "not a file: $Path" }
    $bytes = [System.IO.File]::ReadAllBytes($Path)
    Assert-RawBytes $bytes $Path
    if ($bytes.Length -eq 0) { Fail-Run "invalid JSON in $Path" }
    $raw = [System.Text.Encoding]::ASCII.GetString($bytes)
    if ($raw.Trim().Length -eq 0) { Fail-Run "invalid JSON in $Path" }
    Assert-JsonText $raw $Path
}

# Write the item lists back to the store file.
# Input is Path. It reads the item lists. Output is none. It replaces the
# store file, using a temporary file that it removes. A write failure stops
# the script through the error preference. It has no other side effects.
# Locals are sb, n, comma, defText, text, tmp, and utf8.
# It builds the JSON text, writes a temporary file, and copies it onto the store.
function Write-Store {
    param([string]$Path)
    # Build the root object. Each item has value and default. A comma follows every item but the last.
    $sb = New-Object System.Text.StringBuilder
    [void]$sb.AppendLine('{')
    [void]$sb.AppendLine('  "items": {')
    for ($n = 0; $n -lt $script:names.Count; $n++) {
        $comma = ''
        if ($n -lt ($script:names.Count - 1)) { $comma = ',' }
        $defText = 'false'
        if ($script:defaults[$n]) { $defText = 'true' }
        [void]$sb.AppendLine('    "' + (Escape-Json $script:names[$n]) + '": {')
        [void]$sb.AppendLine('      "value": "' + (Escape-Json $script:values[$n]) + '",')
        [void]$sb.AppendLine('      "default": ' + $defText)
        [void]$sb.AppendLine('    }' + $comma)
    }
    [void]$sb.AppendLine('  }')
    [void]$sb.Append('}')
    # Write the temporary file, copy it onto the store, and remove the temporary file.
    $text = $sb.ToString() + "`n"
    $tmp = "$Path.tmp.$PID"
    $utf8 = New-Object System.Text.UTF8Encoding $false
    [System.IO.File]::WriteAllText($tmp, $text, $utf8)
    try {
        [System.IO.File]::Copy($tmp, $Path, $true)
    } finally {
        if (Test-Path -LiteralPath $tmp) {
            Remove-Item -LiteralPath $tmp -Force -ErrorAction SilentlyContinue
        }
    }
}

# Find an item name in the name list.
# Input is Name. Output is the index, or -1 when the name is absent. It
# reads $script:names. It has no side effects.
# Local n is the index. It returns the first ordinal match.
function Find-Index {
    param([string]$Name)
    for ($n = 0; $n -lt $script:names.Count; $n++) {
        if ($script:names[$n].Equals($Name, [System.StringComparison]::Ordinal)) {
            return $n
        }
    }
    return -1
}

# The value read from stdin for set. get leaves it empty.
$lineValue = ''
if ($op -eq 'set') {
    Trace-Run "set item=$item default=$defaultWord"
    # The stdin bytes, with a trailing CR removed before they become lineValue.
    $rawLine = Read-StdinLineBytes
    Assert-RawBytes $rawLine 'stdin'
    if ($rawLine.Length -gt 0 -and $rawLine[$rawLine.Length - 1] -eq 13) {
        if ($rawLine.Length -eq 1) {
            $rawLine = New-Object byte[] 0
        } else {
            # rawLine without its last byte, which is a CR.
            $trimmed = New-Object byte[] ($rawLine.Length - 1)
            [System.Array]::Copy($rawLine, $trimmed, $trimmed.Length)
            $rawLine = $trimmed
        }
    }
    $lineValue = [System.Text.Encoding]::ASCII.GetString($rawLine)
}

if ($op -eq 'set' -and -not (Test-Path -LiteralPath $filePath)) {
    # UTF-8 without a BOM, used to create an empty store.
    $utf8 = New-Object System.Text.UTF8Encoding $false
    # Create an empty store when set finds no file.
    # Input is none. It reads filePath. Output is none. It writes the empty store.
    # It has no other side effects.
    # It writes {"items":{}} and stops when the write fails.
    try {
        [System.IO.File]::WriteAllText($filePath, "{`"items`":{}}`n", $utf8)
    } catch {
        Fail-Run "cannot create $filePath"
    }
}
Import-Store $filePath

if ($op -eq 'get') {
    Trace-Run "get item=$item"
    # Index of the requested item, or -1 when it is absent.
    $idx = Find-Index $item
    if ($idx -lt 0) {
        [Console]::Out.WriteLine('{"status":"absent"}')
        exit 0
    }
    # The default flag text, true or false, written into the status line.
    $flag = 'false'
    if ($defaults[$idx]) { $flag = 'true' }
    # The JSON status line printed for a stored item.
    $line = '{"status":"stored","value":"' + (Escape-Json $values[$idx]) + '","default":' + $flag + '}'
    [Console]::Out.WriteLine($line)
    exit 0
}

# Index of the requested item, or -1 when it is absent.
$idx = Find-Index $item
if ($idx -lt 0) {
    $names.Add($item)
    $values.Add($lineValue)
    $defaults.Add($defaultYes)
} else {
    $values[$idx] = $lineValue
    $defaults[$idx] = $defaultYes
}
Write-Store $filePath
exit 0
