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
foreach ($arg in $args) {
    $text = [string]$arg
    if ($text.Equals('tron', [System.StringComparison]::OrdinalIgnoreCase)) {
        $script:Trace = $true
        continue
    }
    if ($text.Equals('troff', [System.StringComparison]::OrdinalIgnoreCase)) {
        $script:Trace = $false
        continue
    }
    Fail-Run "unusable arguments: $text"
}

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
    & powershell -NoProfile -File $runner $dir
    if ($LASTEXITCODE -ne 0) { Fail-Run "failed $dir" }
}
exit 0
