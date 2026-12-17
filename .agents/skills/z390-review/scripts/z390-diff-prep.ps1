# Print each bash function, PowerShell function, or Java method a diff
# adds or alters, and each added hunk of every other changed file.
# Paths in the diff are relative to the caller's working directory.

$ErrorActionPreference = 'Stop'

function Fail-Run {
    param([string]$Message)
    [Console]::Error.WriteLine("z390-diff-prep: $Message")
    exit 8
}

function Trace-Run {
    param([string]$Message)
    if ($script:Trace) {
        [Console]::Error.WriteLine("z390-diff-prep: trace $Message")
    }
}

function Read-TextLines {
    param([string]$Path)
    $text = [IO.File]::ReadAllText($Path)
    $text = $text.Replace("`r`n", "`n").Replace("`r", "`n")
    if ($text.EndsWith("`n")) {
        $text = $text.Substring(0, $text.Length - 1)
    }
    if ($text.Length -eq 0) {
        return @()
    }
    return @($text.Split("`n"))
}

function Test-DropPath {
    param([string]$Path)
    $base = [IO.Path]::GetFileName($Path)
    if ($base -ceq 'cases.txt' -or $base -ceq 'fixtures.txt') { return $true }
    if ($base.EndsWith('.md')) { return $true }
    if ([regex]::IsMatch($base, '\.binary\.')) { return $true }
    return $false
}

function Get-FileKind {
    param([string]$Path)
    $base = [IO.Path]::GetFileName($Path)
    if ($base.EndsWith('.java')) { return 'java' }
    if ($base.EndsWith('.ps1')) { return 'powershell' }
    if ($base.EndsWith('.sh')) { return 'bash' }
    if ([regex]::IsMatch($Path, '(^|/)bash/')) { return 'bash' }
    return 'hunk'
}

function Get-JavaName {
    param([string]$Text)
    if ([string]::IsNullOrEmpty($Text)) { return $null }
    if ($Text.StartsWith('//') -or $Text.StartsWith('@')) { return $null }
    if (-not $Text.Contains('(')) { return $null }
    $code = $Text
    $braceAt = $code.IndexOf('{')
    if ($braceAt -ge 0) { $code = $code.Substring(0, $braceAt) }
    $code = $code.TrimEnd()
    if ($code.EndsWith(';')) { return $null }
    $parenAt = $code.IndexOf('(')
    $before = $code.Substring(0, $parenAt).TrimEnd()
    $name = $before
    $spaceAt = $before.LastIndexOf(' ')
    if ($spaceAt -ge 0) { $name = $before.Substring($spaceAt + 1) }
    $dotAt = $name.LastIndexOf('.')
    if ($dotAt -ge 0) { $name = $name.Substring($dotAt + 1) }
    foreach ($word in @('if','for','while','switch','catch','else','try','return','new','do','synchronized','throw')) {
        if ($word -ceq $name) { return $null }
    }
    if (-not [regex]::IsMatch($name, '^[A-Za-z_][A-Za-z0-9_]*$')) { return $null }
    $rest = $code.Substring($parenAt + 1)
    $depth = 1
    $closeAt = -1
    for ($i = 0; $i -lt $rest.Length; $i++) {
        $ch = $rest[$i]
        if ($ch -eq '(') { $depth++ }
        elseif ($ch -eq ')') {
            $depth--
            if ($depth -eq 0) {
                $closeAt = $i
                break
            }
        }
    }
    if ($closeAt -ge 0) {
        $after = $rest.Substring($closeAt + 1).TrimStart()
        $throwsWord = $false
        if ($after.Equals('throws')) { $throwsWord = $true }
        elseif ($after.StartsWith('throws') -and $after.Length -gt 6) {
            if ($after[6] -notmatch '[A-Za-z0-9_]') { $throwsWord = $true }
        }
        if ($after.Length -ne 0 -and -not $after.StartsWith('{') -and -not $throwsWord) { return $null }
    }
    return $name
}

function Get-BashName {
    param([string]$Text)
    $match = [regex]::Match($Text, '^function\s+([A-Za-z_][A-Za-z0-9_]*)')
    if ($match.Success) { return $match.Groups[1].Value }
    $match = [regex]::Match($Text, '^([A-Za-z_][A-Za-z0-9_]*)\s*\(\)')
    if ($match.Success) { return $match.Groups[1].Value }
    return $null
}

function Get-PowerShellName {
    param([string]$Text)
    $match = [regex]::Match($Text, '^function\s+([A-Za-z_][A-Za-z0-9_-]*)')
    if ($match.Success) { return $match.Groups[1].Value }
    return $null
}

function Get-RoutineName {
    param([string]$Lang, [string]$Line)
    $text = $Line.Trim()
    if ($Lang -eq 'java') { return Get-JavaName $text }
    if ($Lang -eq 'bash') { return Get-BashName $text }
    if ($Lang -eq 'powershell') { return Get-PowerShellName $text }
    return $null
}

function Get-BraceSpan {
    param([string[]]$Lines, [int]$Start, [string]$Lang)
    $depth = 0
    $seen = $false
    $inBlock = $false
    $inStr = $false
    $esc = $false
    $quote = [char]0
    for ($i = $Start; $i -lt $Lines.Length; $i++) {
        $s = $Lines[$i]
        if ($null -eq $s) { $s = '' }
        $p = 0
        while ($p -lt $s.Length) {
            $ch = $s[$p]
            if ($esc) {
                $esc = $false
                $p++
                continue
            }
            if ($inStr) {
                if ($ch -eq [char]92) { $esc = $true }
                elseif ($ch -eq $quote) { $inStr = $false }
                $p++
                continue
            }
            if ($inBlock) {
                if ($ch -eq '*' -and ($p + 1) -lt $s.Length -and $s[$p + 1] -eq '/') {
                    $inBlock = $false
                    $p += 2
                    continue
                }
                $p++
                continue
            }
            if ($Lang -eq 'java') {
                if ($ch -eq '/' -and ($p + 1) -lt $s.Length) {
                    $next = $s[$p + 1]
                    if ($next -eq '/') { break }
                    if ($next -eq '*') {
                        $inBlock = $true
                        $p += 2
                        continue
                    }
                }
            } elseif ($ch -eq '#') {
                break
            }
            if ($ch -eq '"' -or $ch -eq "'") {
                $inStr = $true
                $quote = $ch
                $p++
                continue
            }
            if ($ch -eq '{') {
                $depth++
                $seen = $true
            } elseif ($ch -eq '}') {
                if ($depth -gt 0) { $depth-- }
                if ($seen -and $depth -eq 0) {
                    return @{ End = ($i + 1); Braced = $true }
                }
            }
            $p++
        }
    }
    if ($seen) { return @{ End = $Lines.Length; Braced = $true } }
    return @{ End = 0; Braced = $false }
}

function Test-RangeHit {
    param($File, [int]$Start, [int]$End)
    foreach ($hunk in $File.Hunks) {
        foreach ($added in $hunk.Added) {
            if ($added.Line -ge $Start -and $added.Line -le $End) { return $true }
        }
        foreach ($deleted in $hunk.Deleted) {
            if ($deleted.Line -ge $Start -and $deleted.Line -le $End) { return $true }
        }
    }
    return $false
}

function Write-Block {
    param([string]$Path, [int]$Line, [string]$Kind, [string]$Name, [string[]]$Body)
    [Console]::Out.WriteLine("file: $Path")
    [Console]::Out.WriteLine("line: $Line")
    [Console]::Out.WriteLine("kind: $Kind")
    [Console]::Out.WriteLine("name: $Name")
    if ($null -ne $Body) {
        foreach ($row in $Body) {
            [Console]::Out.WriteLine($row)
        }
    }
    [Console]::Out.WriteLine('---')
}

function Add-Outside {
    param($File, $Emitted, $HunkOut)
    foreach ($hunk in $File.Hunks) {
        $rows = New-Object System.Collections.Generic.List[string]
        $first = 0
        foreach ($added in $hunk.Added) {
            $covered = $false
            foreach ($item in $Emitted) {
                if ($item.Braced) {
                    if ($added.Line -ge $item.Start -and $added.Line -le $item.End) { $covered = $true }
                } elseif ($added.Line -ge $item.Start -and $added.Line -lt $item.Next) {
                    $covered = $true
                }
            }
            if (-not $covered) {
                if ($rows.Count -eq 0) { $first = $added.Line }
                $rows.Add($added.Text)
            }
        }
        if ($rows.Count -gt 0) {
            $HunkOut.Add(@{ Line = $first; Body = $rows.ToArray() })
        }
    }
}

function Test-LeavesWork {
    param([string]$Path)
    if ([IO.Path]::IsPathRooted($Path)) { return $true }
    foreach ($seg in ($Path -split '[\\/]')) {
        if ($seg -eq '..') { return $true }
    }
    return $false
}

function Write-Parsed {
    param($File, [string]$Lang)
    if (Test-LeavesWork $File.Path) {
        Fail-Run "path leaves the working directory: $($File.Path)"
    }
    if (-not (Test-Path -LiteralPath $File.Path -PathType Leaf)) {
        Fail-Run "cannot read $($File.Path)"
    }
    $lines = @(Read-TextLines $File.Path)
    $spans = New-Object System.Collections.Generic.List[object]
    for ($i = 0; $i -lt $lines.Length; $i++) {
        $lineNo = $i + 1
        $inside = $false
        foreach ($span in $spans) {
            if ($span.Braced -and $lineNo -gt $span.Start -and $lineNo -le $span.End) { $inside = $true }
        }
        if ($inside) { continue }
        $name = Get-RoutineName $Lang $lines[$i]
        if ([string]::IsNullOrEmpty($name)) { continue }
        $span = Get-BraceSpan $lines $i $Lang
        $spans.Add([pscustomobject]@{
            Start = $lineNo
            End = [int]$span.End
            Braced = [bool]$span.Braced
            Name = $name
        })
    }
    for ($i = 0; $i -lt $spans.Count; $i++) {
        if (($i + 1) -lt $spans.Count) {
            $spans[$i] | Add-Member -NotePropertyName Next -NotePropertyValue $spans[$i + 1].Start
        } else {
            $spans[$i] | Add-Member -NotePropertyName Next -NotePropertyValue ($lines.Length + 1)
        }
    }
    $kindWord = 'function'
    if ($Lang -eq 'java') { $kindWord = 'method' }
    $emitted = New-Object System.Collections.Generic.List[object]
    $routines = New-Object System.Collections.Generic.List[object]
    foreach ($span in $spans) {
        $rows = New-Object System.Collections.Generic.List[string]
        if ($span.Braced) {
            if (Test-RangeHit $File $span.Start $span.End) {
                for ($j = $span.Start; $j -le $span.End; $j++) {
                    $rows.Add($lines[$j - 1])
                }
                $routines.Add(@{ Line = $span.Start; Kind = $kindWord; Name = $span.Name; Body = $rows.ToArray() })
                $emitted.Add([pscustomobject]@{ Start = $span.Start; End = $span.End; Braced = $true; Next = $span.Next })
            }
        } else {
            foreach ($hunk in $File.Hunks) {
                foreach ($added in $hunk.Added) {
                    if ($added.Line -ge $span.Start -and $added.Line -lt $span.Next) {
                        $rows.Add($added.Text)
                    }
                }
            }
            if ($rows.Count -eq 0) {
                $end = $span.Next - 1
                if ($end -lt $span.Start) { $end = $span.Start }
                if (Test-RangeHit $File $span.Start $end) {
                    $rows.Add($lines[$span.Start - 1])
                }
            }
            if ($rows.Count -gt 0) {
                $routines.Add(@{ Line = $span.Start; Kind = $kindWord; Name = $span.Name; Body = $rows.ToArray() })
                $emitted.Add([pscustomobject]@{ Start = $span.Start; End = 0; Braced = $false; Next = $span.Next })
            }
        }
    }
    $hunkOut = New-Object System.Collections.Generic.List[object]
    Add-Outside $File $emitted $hunkOut
    $ri = 0
    $hi = 0
    while ($ri -lt $routines.Count -or $hi -lt $hunkOut.Count) {
        $useHunk = $false
        if ($ri -ge $routines.Count) {
            $useHunk = $true
        } elseif ($hi -lt $hunkOut.Count -and $hunkOut[$hi].Line -lt $routines[$ri].Line) {
            $useHunk = $true
        }
        if ($useHunk) {
            Write-Block $File.Path $hunkOut[$hi].Line 'hunk' '' $hunkOut[$hi].Body
            $hi++
        } else {
            Write-Block $File.Path $routines[$ri].Line $routines[$ri].Kind $routines[$ri].Name $routines[$ri].Body
            $ri++
        }
    }
}

function Write-Hunks {
    param($File)
    foreach ($hunk in $File.Hunks) {
        if ($hunk.Added.Count -eq 0) { continue }
        $rows = New-Object System.Collections.Generic.List[string]
        foreach ($added in $hunk.Added) { $rows.Add($added.Text) }
        Write-Block $File.Path $hunk.Added[0].Line 'hunk' '' $rows.ToArray()
    }
}

$script:Trace = $false
$diffFile = ''
$argList = @($args)
$i = 0
while ($i -lt $argList.Count) {
    $arg = [string]$argList[$i]
    if ($arg.Equals('tron', [StringComparison]::OrdinalIgnoreCase)) {
        $script:Trace = $true
        $i++
        continue
    }
    if ($arg.Equals('troff', [StringComparison]::OrdinalIgnoreCase)) {
        $script:Trace = $false
        $i++
        continue
    }
    if ($arg.Equals('--diff-file', [StringComparison]::OrdinalIgnoreCase)) {
        if ((($i + 1) -ge $argList.Count) -or ([string]$argList[$i + 1]).Length -eq 0) {
            Fail-Run 'unusable arguments: --diff-file needs a value'
        }
        if ($diffFile.Length -gt 0) { Fail-Run 'unusable arguments: --diff-file' }
        $diffFile = [string]$argList[$i + 1]
        $i += 2
        continue
    }
    Fail-Run "unusable arguments: $arg"
}

if ($diffFile.Length -eq 0) { Fail-Run '--diff-file is required' }
if (-not (Test-Path -LiteralPath $diffFile -PathType Leaf)) {
    Fail-Run 'diff file cannot be read'
}

$diffLines = @(Read-TextLines $diffFile)
$files = New-Object System.Collections.Generic.List[object]
$current = $null
$hunk = $null
$inHunk = $false
$newLine = 0
foreach ($raw in $diffLines) {
    $line = [string]$raw
    if ($line.StartsWith('diff --git ')) {
        $current = $null
        $hunk = $null
        $inHunk = $false
        continue
    }
    if ($line.StartsWith('+++ ') -and -not $inHunk) {
        $path = $line.Substring(4)
        $tab = $path.IndexOf("`t")
        if ($tab -ge 0) { $path = $path.Substring(0, $tab) }
        if ($path -ceq '/dev/null') {
            $current = $null
            $inHunk = $false
            continue
        }
        if ($path.StartsWith('b/')) { $path = $path.Substring(2) }
        if (Test-DropPath $path) {
            $current = $null
            $inHunk = $false
            continue
        }
        $current = [pscustomobject]@{
            Path = $path
            Hunks = (New-Object System.Collections.Generic.List[object])
        }
        $files.Add($current)
        $hunk = $null
        $inHunk = $false
        Trace-Run $path
        continue
    }
    if ($line.StartsWith('@@ ')) {
        if ($null -eq $current) { continue }
        $hdr = $line.Substring(3)
        $end = $hdr.IndexOf(' @@')
        if ($end -ge 0) { $hdr = $hdr.Substring(0, $end) }
        $plusAt = $hdr.LastIndexOf('+')
        if ($plusAt -lt 0) { continue }
        $plus = $hdr.Substring($plusAt + 1)
        $comma = $plus.IndexOf(',')
        if ($comma -lt 0) {
            $start = $plus
            $count = '1'
        } else {
            $start = $plus.Substring(0, $comma)
            $count = $plus.Substring($comma + 1)
        }
        if ($start -notmatch '^[0-9]+$' -or $count -notmatch '^[0-9]+$') {
            $inHunk = $false
            $hunk = $null
            continue
        }
        $hunk = [pscustomobject]@{
            Start = [int]$start
            Count = [int]$count
            Added = (New-Object System.Collections.Generic.List[object])
            Deleted = (New-Object System.Collections.Generic.List[object])
        }
        $current.Hunks.Add($hunk)
        $newLine = [int]$start
        $inHunk = $true
        continue
    }
    if ($line.StartsWith('+')) {
        if (-not $inHunk -or $null -eq $hunk) { continue }
        $hunk.Added.Add([pscustomobject]@{ Line = $newLine; Text = $line.Substring(1) })
        $newLine++
        continue
    }
    if ($line.StartsWith('-')) {
        if (-not $inHunk -or $null -eq $hunk) { continue }
        $hunk.Deleted.Add([pscustomobject]@{ Line = $newLine; Text = $line.Substring(1) })
        continue
    }
    if ($line.StartsWith('\') -or $line.Length -eq 0) { continue }
    if ($inHunk) { $newLine++ }
}

foreach ($file in $files) {
    $kind = Get-FileKind $file.Path
    if ($kind -eq 'hunk') {
        Write-Hunks $file
    } else {
        Write-Parsed $file $kind
    }
}

exit 0
