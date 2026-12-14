# Run every skill checks directory, one after another.

$ErrorActionPreference = 'Stop'

function Fail-Run {
    param([string]$Message)
    [Console]::Error.WriteLine("z390-runchecks: $Message")
    exit 8
}

function Trace-Run {
    param([string]$Message)
    if ($script:Trace) {
        [Console]::Error.WriteLine("z390-runchecks: trace $Message")
    }
}

$script:Trace = $false
$pass = @()
foreach ($arg in $args) {
    $text = [string]$arg
    if ($text.Equals('tron', [System.StringComparison]::OrdinalIgnoreCase)) {
        $script:Trace = $true
        $pass += $text
        continue
    }
    if ($text.Equals('troff', [System.StringComparison]::OrdinalIgnoreCase)) {
        $script:Trace = $false
        $pass += $text
        continue
    }
    Fail-Run "unusable arguments: $text"
}

function Get-HostExe {
    $ps = Get-Command -Name powershell.exe -CommandType Application -ErrorAction SilentlyContinue | Select-Object -First 1
    if ($null -ne $ps) { return $ps.Source }
    $pwsh = Get-Command -Name pwsh -CommandType Application -ErrorAction SilentlyContinue | Select-Object -First 1
    if ($null -ne $pwsh) { return $pwsh.Source }
    Fail-Run 'powershell.exe not found'
}

$hostExe = Get-HostExe

$root = Split-Path -Parent $MyInvocation.MyCommand.Path
$runner = Join-Path $root 'skills\checks\run.ps1'
if (-not (Test-Path -LiteralPath $runner -PathType Leaf)) {
    Fail-Run 'runner is missing'
}

$skills = Join-Path $root 'skills'
$dirs = @(Get-ChildItem -LiteralPath $skills -Directory | ForEach-Object {
    $checks = Join-Path $_.FullName 'checks'
    $cases = Join-Path $checks 'cases.txt'
    if (Test-Path -LiteralPath $cases -PathType Leaf) { $checks }
} | Sort-Object)

if ($dirs.Count -eq 0) { Fail-Run 'no checks' }

foreach ($dir in $dirs) {
    Trace-Run $dir
    & $hostExe -NoProfile -File $runner @pass $dir
    if ($LASTEXITCODE -ne 0) { Fail-Run "failed $dir" }
}

function Test-Catalog {
    param([string]$Dir)
    $outFile = Join-Path ([IO.Path]::GetTempPath()) ('z390-cat-out-' + [guid]::NewGuid().ToString('n'))
    $errFile = Join-Path ([IO.Path]::GetTempPath()) ('z390-cat-err-' + [guid]::NewGuid().ToString('n'))
    $proc = Start-Process -FilePath $hostExe -ArgumentList @('-NoProfile','-File',$runner,$Dir) -Wait -PassThru -NoNewWindow -RedirectStandardOutput $outFile -RedirectStandardError $errFile
    $outText = ''
    $errText = ''
    if (Test-Path -LiteralPath $outFile) { $outText = [IO.File]::ReadAllText($outFile) }
    if (Test-Path -LiteralPath $errFile) { $errText = [IO.File]::ReadAllText($errFile) }
    Remove-Item -LiteralPath $outFile, $errFile -Force -ErrorAction SilentlyContinue
    if ($proc.ExitCode -ne 8) { Fail-Run "failed $Dir" }
    foreach ($raw in [IO.File]::ReadAllLines((Join-Path $Dir 'expect.txt'))) {
        $line = $raw.TrimEnd("`r")
        if ($line.Length -eq 0 -or $line.StartsWith('#')) { continue }
        if ($line.StartsWith('bash-')) { continue }
        $mark = $line.IndexOf(':')
        if ($mark -lt 1) { Fail-Run "failed $Dir" }
        $kind = $line.Substring(0, $mark)
        $text = $line.Substring($mark + 1)
        if ($text.StartsWith(' ')) { $text = $text.Substring(1) }
        $hay = $null
        if ($kind -eq 'stderr' -or $kind -eq 'powershell-stderr') { $hay = $errText }
        elseif ($kind -eq 'stdout' -or $kind -eq 'powershell-stdout') { $hay = $outText }
        else { Fail-Run "failed $Dir" }
        if (-not $hay.Contains($text)) { Fail-Run "failed $Dir" }
    }
}

$catalogs = @(Get-ChildItem -LiteralPath (Join-Path $root 'selftest') -Directory -ErrorAction SilentlyContinue | ForEach-Object {
    $checks = Join-Path $_.FullName 'checks'
    $expect = Join-Path $checks 'expect.txt'
    if (Test-Path -LiteralPath $expect -PathType Leaf) { $checks }
} | Sort-Object)
foreach ($dir in $catalogs) { Test-Catalog $dir }

function Test-Trace {
    param([string[]]$TraceArgs, [bool]$WantTrace)
    $outFile = Join-Path ([IO.Path]::GetTempPath()) ('z390-trace-out-' + [guid]::NewGuid().ToString('n'))
    $errFile = Join-Path ([IO.Path]::GetTempPath()) ('z390-trace-err-' + [guid]::NewGuid().ToString('n'))
    $proc = Start-Process -FilePath $hostExe -ArgumentList (@('-NoProfile','-File',$runner) + $TraceArgs) -Wait -PassThru -NoNewWindow -RedirectStandardOutput $outFile -RedirectStandardError $errFile
    $errText = ''
    if (Test-Path -LiteralPath $errFile) { $errText = [IO.File]::ReadAllText($errFile) }
    Remove-Item -LiteralPath $outFile, $errFile -Force -ErrorAction SilentlyContinue
    if ($proc.ExitCode -ne 0) { Fail-Run "failed trace" }
    $has = $errText.Contains('z390-checks: trace')
    if ($WantTrace -and -not $has) { Fail-Run 'trace missing' }
    if (-not $WantTrace -and $has) { Fail-Run 'trace present' }
}

$traceDir = Join-Path $root 'selftest\trace\checks'
Test-Trace @('tron', $traceDir) $true
Test-Trace @('tron','troff', $traceDir) $false
exit 0
