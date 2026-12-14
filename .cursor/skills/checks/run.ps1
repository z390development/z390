# Run the PowerShell flavour of one skill's regression cases.

$ErrorActionPreference = 'Stop'

function Fail-Run {
    param([string]$Message)
    [Console]::Error.WriteLine("z390-checks: $Message")
    exit 8
}

if ($args.Count -ne 1 -or -not (Test-Path -LiteralPath $args[0] -PathType Container)) {
    Fail-Run 'usage: run.ps1 <checks-directory>'
}

$checks = (Resolve-Path -LiteralPath $args[0]).Path
$skill = Split-Path -Parent $checks
$scriptDir = Join-Path $skill 'scripts'
$script:Scripts = @(Get-ChildItem -LiteralPath $scriptDir -Filter '*.ps1' -File)
if ($script:Scripts.Count -eq 0) { Fail-Run 'no PowerShell script' }

$work = Join-Path ([IO.Path]::GetTempPath()) ('z390-checks-' + [guid]::NewGuid().ToString('n'))
New-Item -ItemType Directory -Path $work | Out-Null
$failed = 0
$seen = 0

function New-GhExe {
    param([string]$Dir, [string]$OutText, [string]$ErrText, [int]$Code)
    $src = @"
using System;
class FakeGh {
  static int Main() {
    Console.Out.WriteLine("$OutText");
    Console.Error.WriteLine("$ErrText");
    return $Code;
  }
}
"@
    $provider = New-Object Microsoft.CSharp.CSharpCodeProvider
    $params = New-Object System.CodeDom.Compiler.CompilerParameters
    $params.GenerateExecutable = $true
    $params.GenerateInMemory = $false
    $params.OutputAssembly = Join-Path $Dir 'gh.exe'
    $result = $provider.CompileAssemblyFromSource($params, $src)
    if ($result.Errors.HasErrors) {
        Fail-Run 'gh stub did not compile'
    }
}

function Read-Cases {
    param([string]$Path)
    $cases = @()
    $map = @{}
    foreach ($line in [IO.File]::ReadAllLines($Path)) {
        if ($line.Length -eq 0 -or $line.StartsWith('#')) {
            if ($map.Count -gt 0) {
                $cases += ,$map
                $map = @{}
            }
            continue
        }
        $idx = $line.IndexOf(':')
        if ($idx -lt 1) { return $null }
        $key = $line.Substring(0, $idx)
        $val = $line.Substring($idx + 1)
        if ($val.StartsWith(' ')) { $val = $val.Substring(1) }
        $map[$key] = $val
    }
    if ($map.Count -gt 0) { $cases += ,$map }
    return ,$cases
}

function Get-FixtureBody {
    param([string]$Name)
    $path = Join-Path $checks 'fixtures.txt'
    $lines = [IO.File]::ReadAllLines($path)
    $want = "!!!!!!!!!! $Name"
    $capturing = $false
    $found = $false
    $buf = New-Object System.Text.StringBuilder
    foreach ($line in $lines) {
        if ($line.StartsWith('!!!!!!!!!! ')) {
            if ($capturing) { return $buf.ToString() }
            if ($line -ceq $want) {
                $capturing = $true
                $found = $true
            }
            continue
        }
        if ($capturing) {
            [void]$buf.Append($line)
            [void]$buf.Append("`n")
        }
    }
    if ($found) { return $buf.ToString() }
    return $null
}

function Write-PathSections {
    param([string]$Root)
    $path = Join-Path $checks 'fixtures.txt'
    if (-not (Test-Path -LiteralPath $path -PathType Leaf)) { return }
    $lines = [IO.File]::ReadAllLines($path)
    $id = $null
    $utf8 = New-Object System.Text.UTF8Encoding $false
    foreach ($line in $lines) {
        if ($line.StartsWith('!!!!!!!!!! ')) {
            $id = $null
            $name = $line.Substring(11)
            if ($name.Contains('/')) {
                $id = $name
                $dest = Join-Path $Root ($name -replace '/','\')
                $parent = Split-Path -Parent $dest
                if (-not (Test-Path -LiteralPath $parent)) {
                    New-Item -ItemType Directory -Path $parent -Force | Out-Null
                }
                [IO.File]::WriteAllText($dest, '', $utf8)
            }
            continue
        }
        if ($null -ne $id) {
            $dest = Join-Path $Root ($id -replace '/','\')
            [IO.File]::AppendAllText($dest, $line + "`n", $utf8)
        }
    }
}

try {
    $caseFile = Join-Path $checks 'cases.txt'
    if (-not (Test-Path -LiteralPath $caseFile)) { Fail-Run 'no cases' }
    $cases = Read-Cases $caseFile
    if ($null -eq $cases) { Fail-Run 'unreadable cases' }
    Write-PathSections $work
    foreach ($map in @($cases)) {
        $seen++
        if (-not $map.ContainsKey('name')) {
            [Console]::Error.WriteLine('FAIL case missing name')
            $failed++
            continue
        }
        $name = $map['name']
        $known = @('name','args','exit','stdout','stdout-contains','stderr-contains','stderr-prefix','start','stdin','start-file','stdin-file','file-contains','body','file','result','flavour','readonly','gh-exit','gh-stdout','gh-stderr','script','diff-file')
        $unknown = @($map.Keys | Where-Object { $known -notcontains $_ })
        if ($unknown.Count -gt 0) {
            [Console]::Error.WriteLine("FAIL $name unknown field $($unknown -join ',')")
            $failed++
            continue
        }
        if ($map.ContainsKey('flavour') -and $map['flavour'] -eq 'bash') {
            Write-Host "SKIP $name"
            continue
        }
        if (-not $map.ContainsKey('exit')) {
            [Console]::Error.WriteLine("FAIL $name missing exit")
            $failed++
            continue
        }
        $chosen = $null
        if ($map.ContainsKey('script')) {
            $want = $map['script']
            $hits = @($script:Scripts | Where-Object { $_.BaseName -ceq $want })
            if ($hits.Count -eq 1) { $chosen = $hits[0] }
            if ($null -eq $chosen) {
                [Console]::Error.WriteLine("FAIL $name script not found")
                $failed++
                continue
            }
        } elseif ($script:Scripts.Count -eq 1) {
            $chosen = $script:Scripts[0]
        } else {
            [Console]::Error.WriteLine("FAIL $name script is required")
            $failed++
            continue
        }
        $scriptPath = $chosen.FullName
        $base = $chosen.BaseName

        $dest = Join-Path $work "$name.json"
        if (Test-Path -LiteralPath $dest) { Remove-Item -LiteralPath $dest -Force }
        $utf8 = New-Object System.Text.UTF8Encoding $false
        if ($map.ContainsKey('start')) {
            $body = Get-FixtureBody $map['start']
            if ($null -eq $body) {
                [Console]::Error.WriteLine("FAIL $name missing section $($map['start'])")
                $failed++
                continue
            }
            [IO.File]::WriteAllText($dest, $body, $utf8)
        } elseif ($map.ContainsKey('start-file')) {
            [IO.File]::Copy((Join-Path $checks (Join-Path 'files' $map['start-file'])), $dest)
        }
        if ($map.ContainsKey('readonly') -and $map['readonly'] -eq 'yes' -and (Test-Path -LiteralPath $dest)) {
            $item = Get-Item -LiteralPath $dest
            $item.Attributes = $item.Attributes -bor [IO.FileAttributes]::ReadOnly
        }
        $before = $null
        if (Test-Path -LiteralPath $dest) { $before = [IO.File]::ReadAllBytes($dest) }

        $oldPath = $env:PATH
        if ($map.ContainsKey('gh-exit')) {
            $stubDir = Join-Path $work "gh-$name"
            New-Item -ItemType Directory -Path $stubDir | Out-Null
            $ghOut = ''
            $ghErr = ''
            if ($map.ContainsKey('gh-stdout')) { $ghOut = $map['gh-stdout'] }
            if ($map.ContainsKey('gh-stderr')) { $ghErr = $map['gh-stderr'] }
            New-GhExe $stubDir $ghOut $ghErr ([int]$map['gh-exit'])
            $env:PATH = "$stubDir;$oldPath"
        }

        $argList = @()
        if ($map.ContainsKey('args') -and $map['args'].Length -gt 0) {
            $argList = @($map['args'].Split(' '))
        }
        if ($map.ContainsKey('body')) {
            $bodyText = Get-FixtureBody $map['body']
            if ($null -eq $bodyText) {
                [Console]::Error.WriteLine("FAIL $name missing section $($map['body'])")
                $failed++
                continue
            }
            $bodyPath = Join-Path $work "$name.body"
            [IO.File]::WriteAllText($bodyPath, $bodyText, $utf8)
            $argList += @('--body-file', $bodyPath)
        }
        if ($base -eq 'z390-config') { $argList += @('--file', $dest) }
        if ($map.ContainsKey('diff-file')) {
            $diffPath = Join-Path $work (Join-Path 'files' $map['diff-file'])
            if (-not (Test-Path -LiteralPath $diffPath -PathType Leaf)) {
                [Console]::Error.WriteLine("FAIL $name missing section files/$($map['diff-file'])")
                $failed++
                continue
            }
            $argList += @('--diff-file', $diffPath)
        }
        $outFile = Join-Path $work "$name.out"
        $errFile = Join-Path $work "$name.err"
        $startInfo = @{
            FilePath = 'powershell'
            ArgumentList = @('-NoProfile','-File',$scriptPath) + $argList
            Wait = $true
            NoNewWindow = $true
            PassThru = $true
            RedirectStandardOutput = $outFile
            RedirectStandardError = $errFile
        }
        $feed = $null
        if ($map.ContainsKey('stdin')) {
            $stdinBody = Get-FixtureBody $map['stdin']
            if ($null -eq $stdinBody) {
                [Console]::Error.WriteLine("FAIL $name missing section $($map['stdin'])")
                $failed++
                continue
            }
            $feed = Join-Path $work "$name.stdin"
            [IO.File]::WriteAllText($feed, $stdinBody, $utf8)
        } elseif ($map.ContainsKey('stdin-file')) {
            $feed = Join-Path $checks (Join-Path 'files' $map['stdin-file'])
        }
        if ($feed) {
            $startInfo['RedirectStandardInput'] = $feed
        }
        if ($map.ContainsKey('diff-file')) {
            $startInfo['WorkingDirectory'] = $work
        }
        $proc = Start-Process @startInfo
        $rc = $proc.ExitCode
        $env:PATH = $oldPath
        if (Test-Path -LiteralPath $dest) {
            $item = Get-Item -LiteralPath $dest
            if ($item.Attributes -band [IO.FileAttributes]::ReadOnly) {
                $item.Attributes = $item.Attributes -bxor [IO.FileAttributes]::ReadOnly
            }
        }

        $mismatch = ''
        if ($rc -ne [int]$map['exit']) { $mismatch = "exit $rc expected $($map['exit'])" }
        $actualOut = ([IO.File]::ReadAllText($outFile)).TrimEnd("`r","`n")
        $actualErr = ([IO.File]::ReadAllText($errFile)).TrimEnd("`r","`n")
        if ($map.ContainsKey('stdout') -and $actualOut -cne $map['stdout']) {
            $mismatch += " stdout [$actualOut]"
        }
        if ($map.ContainsKey('stdout-contains') -and -not $actualOut.Contains($map['stdout-contains'])) {
            $mismatch += ' stdout-contains'
        }
        if ($map.ContainsKey('stderr-contains') -and -not $actualErr.Contains($map['stderr-contains'])) {
            $mismatch += " stderr [$actualErr]"
        }
        if ($map.ContainsKey('stderr-prefix') -and -not $actualErr.StartsWith($map['stderr-prefix'])) {
            $mismatch += " stderr-prefix [$actualErr]"
        }
        if ($map.ContainsKey('file')) {
            $fileResult = $map['file']
            if ($fileResult -eq 'unchanged') {
                $same = $false
                if ((Test-Path -LiteralPath $dest) -and $null -ne $before) {
                    $after = [IO.File]::ReadAllBytes($dest)
                    $same = ($before.Length -eq $after.Length)
                    for ($i = 0; $i -lt $before.Length -and $same; $i++) {
                        if ($before[$i] -ne $after[$i]) { $same = $false }
                    }
                }
                if (-not $same) { $mismatch += ' file-changed' }
            } elseif ($fileResult -eq 'absent') {
                if (Test-Path -LiteralPath $dest) { $mismatch += ' file-created' }
            } elseif ($fileResult -eq 'hello') {
                if (-not (Test-Path -LiteralPath $dest)) {
                    $mismatch += ' value'
                } else {
                    $text = [Text.Encoding]::ASCII.GetString([IO.File]::ReadAllBytes($dest))
                    if (-not $text.Contains('"hello"')) { $mismatch += ' value' }
                }
            } elseif ($fileResult -eq 'saved') {
                $savedOk = $false
                if ($map.ContainsKey('result') -and (Test-Path -LiteralPath $dest)) {
                    $expect = [IO.File]::ReadAllBytes((Join-Path $checks (Join-Path 'files' $map['result'])))
                    $after = [IO.File]::ReadAllBytes($dest)
                    $savedOk = ($expect.Length -eq $after.Length)
                    for ($i = 0; $i -lt $expect.Length -and $savedOk; $i++) {
                        if ($expect[$i] -ne $after[$i]) { $savedOk = $false }
                    }
                }
                if (-not $savedOk) { $mismatch += ' saved' }
            } else {
                $mismatch += ' file-result'
            }
        }
        if ($map.ContainsKey('file-contains')) {
            $storeText = ''
            if (Test-Path -LiteralPath $dest) {
                $storeText = [IO.File]::ReadAllText($dest)
            }
            if (-not $storeText.Contains($map['file-contains'])) { $mismatch += ' file-contains' }
        }
        if ($mismatch) {
            [Console]::Error.WriteLine("FAIL $name $mismatch")
            $failed++
        } else {
            Write-Host "PASS $name"
        }
    }
} finally {
    if (Test-Path -LiteralPath $work) {
        Get-ChildItem -LiteralPath $work -Recurse -Force -ErrorAction SilentlyContinue | ForEach-Object {
            if (-not $_.PSIsContainer) {
                $_.Attributes = [IO.FileAttributes]::Normal
            }
        }
        Remove-Item -LiteralPath $work -Recurse -Force -ErrorAction SilentlyContinue
    }
}

if ($seen -eq 0) { Fail-Run 'no cases' }
if ($failed -ne 0) { exit 8 }
exit 0
