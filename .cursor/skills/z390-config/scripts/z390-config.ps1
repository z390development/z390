# Read or write one item in z390-config.json.

$ErrorActionPreference = 'Stop'

function Fail-Run {
    param([string]$Message)
    [Console]::Error.WriteLine("z390-config: $Message")
    exit 8
}

function Trace-Run {
    param([string]$Message)
    if ($script:Trace) {
        [Console]::Error.WriteLine("z390-config: trace $Message")
    }
}

function Test-Switch {
    param([string]$Arg, [string]$Name)
    return $Arg.Equals($Name, [System.StringComparison]::OrdinalIgnoreCase)
}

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

$script:Trace = $false
$op = ''
$item = $null
$itemSet = $false
$defaultWord = ''
$defaultSet = $false
$filePath = ''

$script:ArgList = @($args)
$i = 0
while ($i -lt $script:ArgList.Count) {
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
    $skillDir = Split-Path -Parent $PSScriptRoot
    $filePath = Join-Path $skillDir 'z390-config.json'
}

$names = New-Object System.Collections.Generic.List[string]
$values = New-Object System.Collections.Generic.List[string]
$defaults = New-Object System.Collections.Generic.List[bool]

function Import-Store {
    param([string]$Path)
    $script:names.Clear()
    $script:values.Clear()
    $script:defaults.Clear()
    # No file means the empty store: the item's value is not specified.
    if (-not (Test-Path -LiteralPath $Path)) {
        return
    }
    $itemInfo = Get-Item -LiteralPath $Path -ErrorAction Stop
    if ($itemInfo.PSIsContainer) { Fail-Run "not a file: $Path" }
    $utf8 = New-Object System.Text.UTF8Encoding $false
    $raw = [System.IO.File]::ReadAllText($Path, $utf8)
    if ($raw.Length -gt 0 -and [int]$raw[0] -eq 0xFEFF) {
        $raw = $raw.Substring(1)
    }
    if ($raw.Trim().Length -eq 0) { Fail-Run "invalid JSON in $Path" }
    Add-Type -AssemblyName System.Web.Extensions
    $serializer = New-Object System.Web.Script.Serialization.JavaScriptSerializer
    try {
        $parsed = $serializer.DeserializeObject($raw)
    } catch {
        Fail-Run "invalid JSON in $Path"
    }
    if ($parsed -isnot [System.Collections.IDictionary]) {
        Fail-Run "invalid JSON in $Path"
    }
    $items = $null
    $sawItems = $false
    foreach ($key in @($parsed.Keys)) {
        if ([string]$key -ceq 'items') {
            if ($sawItems) { Fail-Run "invalid JSON in $Path" }
            $sawItems = $true
            $items = $parsed[$key]
        } else {
            Fail-Run "unsupported JSON in ${Path}: unexpected member $key"
        }
    }
    if (-not $sawItems -or $null -eq $items) { Fail-Run "invalid JSON in ${Path}: items is missing" }
    if ($items -isnot [System.Collections.IDictionary]) {
        Fail-Run "invalid JSON in ${Path}: items is not an object"
    }
    foreach ($entryName in @($items.Keys)) {
        foreach ($existing in $script:names) {
            if ($existing.Equals([string]$entryName, [System.StringComparison]::Ordinal)) {
                Fail-Run "invalid JSON in ${Path}: duplicate item $entryName"
            }
        }
        $body = $items[$entryName]
        if ($body -isnot [System.Collections.IDictionary]) {
            Fail-Run "item $entryName has no value"
        }
        $seenValue = $false
        $seenDefault = $false
        $entryValue = ''
        $entryDefault = $false
        foreach ($fieldName in @($body.Keys)) {
            if ([string]$fieldName -ceq 'value') {
                if ($seenValue) { Fail-Run "invalid JSON in $Path" }
                $seenValue = $true
                $fieldValue = $body[$fieldName]
                if ($null -eq $fieldValue) { Fail-Run "item $entryName has no value" }
                if ($fieldValue -isnot [string]) { Fail-Run "item $entryName value is not a string" }
                $entryValue = [string]$fieldValue
            } elseif ([string]$fieldName -ceq 'default') {
                if ($seenDefault) { Fail-Run "invalid JSON in $Path" }
                $seenDefault = $true
                $fieldValue = $body[$fieldName]
                if ($fieldValue -isnot [bool]) { Fail-Run "item $entryName default is not a boolean" }
                $entryDefault = [bool]$fieldValue
            } else {
                Fail-Run "unsupported JSON in ${Path}: unexpected member $fieldName"
            }
        }
        if (-not $seenValue) { Fail-Run "item $entryName has no value" }
        if (-not $seenDefault) { Fail-Run "item $entryName default is not a boolean" }
        $script:names.Add([string]$entryName)
        $script:values.Add($entryValue)
        $script:defaults.Add($entryDefault)
    }
}

function Write-Store {
    param([string]$Path)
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
    $text = $sb.ToString() + "`n"
    $tmp = "$Path.tmp.$PID"
    $utf8 = New-Object System.Text.UTF8Encoding $false
    [System.IO.File]::WriteAllText($tmp, $text, $utf8)
    try {
        [System.IO.File]::Copy($tmp, $Path, $true)
    } finally {
        Remove-Item -LiteralPath $tmp -Force -ErrorAction SilentlyContinue
    }
}

function Find-Index {
    param([string]$Name)
    for ($n = 0; $n -lt $script:names.Count; $n++) {
        if ($script:names[$n].Equals($Name, [System.StringComparison]::Ordinal)) {
            return $n
        }
    }
    return -1
}

if ($op -eq 'set' -and -not (Test-Path -LiteralPath $filePath)) {
    $utf8 = New-Object System.Text.UTF8Encoding $false
    try {
        [System.IO.File]::WriteAllText($filePath, "{`"items`":{}}`n", $utf8)
    } catch {
        Fail-Run "cannot create $filePath"
    }
}
Import-Store $filePath

if ($op -eq 'get') {
    Trace-Run "get item=$item"
    $idx = Find-Index $item
    if ($idx -lt 0) {
        [Console]::Out.WriteLine('{"status":"absent"}')
        exit 0
    }
    $flag = 'false'
    if ($defaults[$idx]) { $flag = 'true' }
    $line = '{"status":"stored","value":"' + (Escape-Json $values[$idx]) + '","default":' + $flag + '}'
    [Console]::Out.WriteLine($line)
    exit 0
}

Trace-Run "set item=$item default=$defaultWord"
$lineValue = [Console]::In.ReadLine()
if ($null -eq $lineValue) { $lineValue = '' }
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
