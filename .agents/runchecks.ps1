# Run every skill checks directory, then the selftest catalogs.
# Input is optional tron and troff switches, which are passed on to the
# skill checks runner. Skill-check output is the runner's PASS and FAIL
# lines. Exit 0 when every skill checks directory passes and every
# selftest catalog fails as its expect.txt requires. A bad argument or a
# missing runner writes z390-runchecks: on stderr and exits 8. A selftest
# directory with no expect.txt is skipped. Selftest stdout and stderr are
# captured. A mismatch writes z390-runchecks: failed and that directory,
# then exits 8.
# It reads cases under this directory and writes temporary files for each
# selftest run. It does not change the caller's directory.
# It rejects arguments other than tron and troff, runs each skill checks
# directory, checks each selftest catalog, then checks that tron and troff
# turn the runner's trace on and off.

# ErrorActionPreference stops the script on an error.
$ErrorActionPreference = 'Stop'

# Report an error and stop.
# Input is Message. Output is z390-runchecks: and that text on stderr, and
# exit 8. It has no side effects.
# It writes the line and exits.
function Fail-Run {
    param([string]$Message)
    [Console]::Error.WriteLine("z390-runchecks: $Message")
    exit 8
}

# Write a trace line when tracing is on.
# Input is Message. Output is z390-runchecks: trace and that text on
# stderr when $script:Trace is true, and nothing when it is false. It has
# no side effects.
# It tests the flag and writes the line.
function Trace-Run {
    param([string]$Message)
    if ($script:Trace) {
        [Console]::Error.WriteLine("z390-runchecks: trace $Message")
    }
}

# True after tron until troff. pass holds the tron and troff words forwarded to the runner.
$script:Trace = $false
$pass = @()
# arg is one script argument. text is that argument as a string.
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

# Choose powershell.exe, or pwsh when powershell.exe is absent.
# Input is none. Output is the executable path. It has no side effects.
# It stops with z390-runchecks: when neither command exists.
# It looks up powershell.exe, then pwsh.
function Get-HostExe {
    # ps is powershell.exe, when it is on the path.
    $ps = Get-Command -Name powershell.exe -CommandType Application -ErrorAction SilentlyContinue | Select-Object -First 1
    if ($null -ne $ps) { return $ps.Source }
    # pwsh is the PowerShell command, when powershell.exe is absent.
    $pwsh = Get-Command -Name pwsh -CommandType Application -ErrorAction SilentlyContinue | Select-Object -First 1
    if ($null -ne $pwsh) { return $pwsh.Source }
    Fail-Run 'powershell.exe not found'
}

# The PowerShell host used to start the runner.
$hostExe = Get-HostExe

# This script's directory, and the PowerShell checks runner beside it.
$root = Split-Path -Parent $MyInvocation.MyCommand.Path
$runner = Join-Path $root 'skills\checks\run.ps1'
if (-not (Test-Path -LiteralPath $runner -PathType Leaf)) {
    Fail-Run "runner is missing: $runner"
}

# The skills directory, and each checks directory under it that has cases.txt.
$skills = Join-Path $root 'skills'
$dirs = @(Get-ChildItem -LiteralPath $skills -Directory | ForEach-Object {
    # checks is one skill's checks directory. cases is its cases.txt path.
    $checks = Join-Path $_.FullName 'checks'
    $cases = Join-Path $checks 'cases.txt'
    if (Test-Path -LiteralPath $cases -PathType Leaf) { $checks }
} | Sort-Object)

if ($dirs.Count -eq 0) { Fail-Run "no checks in $skills" }

# Skill checks. dir is one checks directory. A runner failure stops the script.
foreach ($dir in $dirs) {
    Trace-Run $dir
    & $hostExe -NoProfile -File $runner @pass $dir
    if ($LASTEXITCODE -ne 0) { Fail-Run "failed $dir" }
}

# Run one selftest catalog and require exit 8 plus the expect.txt lines.
# Input is Dir, a checks directory. Output is none on success. A mismatch
# writes z390-runchecks: on stderr and exits 8. It writes and deletes two
# temporary files for the runner's stdout and stderr.
# Locals are outFile, errFile, proc, outText, errText, raw, line, mark,
# kind, text, and hay.
# It starts the runner, then matches each expect.txt field against the
# captured stream. Lines for the bash flavour are skipped.
function Test-Catalog {
    param([string]$Dir)
    # Start the runner and capture its stdout and stderr.
    $outFile = Join-Path ([IO.Path]::GetTempPath()) ('z390-cat-out-' + [guid]::NewGuid().ToString('n'))
    $errFile = Join-Path ([IO.Path]::GetTempPath()) ('z390-cat-err-' + [guid]::NewGuid().ToString('n'))
    $proc = Start-Process -FilePath $hostExe -ArgumentList @('-NoProfile','-File',$runner,$Dir) -Wait -PassThru -NoNewWindow -RedirectStandardOutput $outFile -RedirectStandardError $errFile
    # Read the captures, then delete the temporary files.
    $outText = ''
    $errText = ''
    if (Test-Path -LiteralPath $outFile) { $outText = [IO.File]::ReadAllText($outFile) }
    if (Test-Path -LiteralPath $errFile) { $errText = [IO.File]::ReadAllText($errFile) }
    Remove-Item -LiteralPath $outFile, $errFile -Force -ErrorAction SilentlyContinue
    # Require exit 8, then match each remaining expect.txt field.
    if ($proc.ExitCode -ne 8) { Fail-Run "failed $Dir" }
    # raw is one expect.txt line.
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

# Each selftest checks directory that has expect.txt.
$catalogs = @(Get-ChildItem -LiteralPath (Join-Path $root 'selftest') -Directory -ErrorAction SilentlyContinue | ForEach-Object {
    # checks is one selftest checks directory. expect is its expect.txt path.
    $checks = Join-Path $_.FullName 'checks'
    $expect = Join-Path $checks 'expect.txt'
    if (Test-Path -LiteralPath $expect -PathType Leaf) { $checks }
} | Sort-Object)
# Selftest catalogs. dir is one checks directory. Each must fail as expect.txt says.
foreach ($dir in $catalogs) { Test-Catalog $dir }

# Run the trace selftest and require the trace line to be present or absent.
# Input is TraceArgs, the runner arguments, and WantTrace, whether the
# trace line must appear. Output is none on success. A wrong exit or a
# wrong trace line writes z390-runchecks: on stderr and exits 8. It writes
# and deletes two temporary files.
# Locals are outFile, errFile, proc, errText, and has.
# It starts the runner and looks for z390-checks: trace on stderr.
function Test-Trace {
    param([string[]]$TraceArgs, [bool]$WantTrace)
    $outFile = Join-Path ([IO.Path]::GetTempPath()) ('z390-trace-out-' + [guid]::NewGuid().ToString('n'))
    $errFile = Join-Path ([IO.Path]::GetTempPath()) ('z390-trace-err-' + [guid]::NewGuid().ToString('n'))
    $proc = Start-Process -FilePath $hostExe -ArgumentList (@('-NoProfile','-File',$runner) + $TraceArgs) -Wait -PassThru -NoNewWindow -RedirectStandardOutput $outFile -RedirectStandardError $errFile
    $errText = ''
    if (Test-Path -LiteralPath $errFile) { $errText = [IO.File]::ReadAllText($errFile) }
    Remove-Item -LiteralPath $outFile, $errFile -Force -ErrorAction SilentlyContinue
    $has = $errText.Contains('z390-checks: trace')
    if ($proc.ExitCode -ne 0 -or ($WantTrace -and -not $has) -or (-not $WantTrace -and $has)) {
        Fail-Run 'failed trace'
    }
}

# The selftest catalog used to check tron and troff.
$traceDir = Join-Path $root 'selftest\trace\checks'
Test-Trace @('tron', $traceDir) $true
Test-Trace @('tron','troff', $traceDir) $false
exit 0
