# Run the PowerShell flavour of one skill's regression cases.

$ErrorActionPreference = 'Stop'

function Fail-Run {
    param([string]$Message)
    [Console]::Error.WriteLine("z390-checks: $Message")
    exit 8
}

$script:Trace = $false
$dirArg = $null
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
    if ($null -ne $dirArg) { Fail-Run 'usage: run.ps1 <checks-directory>' }
    $dirArg = $text
}
if ($null -eq $dirArg -or -not (Test-Path -LiteralPath $dirArg -PathType Container)) {
    Fail-Run 'usage: run.ps1 <checks-directory>'
}

function Trace-Run {
    param([string]$Message)
    if ($script:Trace) {
        [Console]::Error.WriteLine("z390-checks: trace $Message")
    }
}

function Get-HostExe {
    $ps = Get-Command -Name powershell.exe -CommandType Application -ErrorAction SilentlyContinue | Select-Object -First 1
    if ($null -ne $ps) { return $ps.Source }
    $pwsh = Get-Command -Name pwsh -CommandType Application -ErrorAction SilentlyContinue | Select-Object -First 1
    if ($null -ne $pwsh) { return $pwsh.Source }
    Fail-Run 'powershell.exe not found'
}

$script:HostExe = Get-HostExe
$checks = (Resolve-Path -LiteralPath $dirArg).Path
Trace-Run $checks
$skill = Split-Path -Parent $checks
$scriptDir = Join-Path $skill 'scripts'
$script:Scripts = @(Get-ChildItem -LiteralPath $scriptDir -Filter '*.ps1' -File)
if ($script:Scripts.Count -eq 0) { Fail-Run 'no PowerShell script' }

$work = Join-Path ([IO.Path]::GetTempPath()) ('z390-checks-' + [guid]::NewGuid().ToString('n'))
New-Item -ItemType Directory -Path $work | Out-Null
$failed = 0
$seen = 0

function New-GhCmd {
    param([string]$Dir)
    $cmd = @'
@echo off
>"%~dp0args" echo(%*
type "%~dp0out"
type "%~dp0err" 1>&2
set /p Z390CODE=<"%~dp0code"
echo %Z390CODE%| findstr /r "^[0-9][0-9]*$" >nul || exit /b 1
exit /b %Z390CODE%
'@
    $utf8 = New-Object System.Text.UTF8Encoding $false
    $text = $cmd -replace "`r`n", "`n" -replace "`n", "`r`n"
    [IO.File]::WriteAllText((Join-Path $Dir 'gh.cmd'), $text, $utf8)
}

function Get-GhStandin {
    if ($script:GhStandin -and (Test-Path -LiteralPath $script:GhStandin)) { return $script:GhStandin }
    $dest = Join-Path $work 'gh-standin.exe'
    $src = @'
using System;
using System.IO;
public class Z390GhStandin {
    public static int Main(string[] args) {
        string dir = AppDomain.CurrentDomain.BaseDirectory;
        File.WriteAllText(Path.Combine(dir, "args"), string.Join(" ", args) + Environment.NewLine);
        string outPath = Path.Combine(dir, "out");
        string errPath = Path.Combine(dir, "err");
        string codePath = Path.Combine(dir, "code");
        if (File.Exists(outPath)) Console.Out.Write(File.ReadAllText(outPath));
        if (File.Exists(errPath)) Console.Error.Write(File.ReadAllText(errPath));
        string codeText = File.Exists(codePath) ? File.ReadAllText(codePath).Trim() : "";
        int code;
        if (codeText.Length == 0 || !int.TryParse(codeText, out code) || code < 0) return 1;
        return code;
    }
}
'@
    Add-Type -TypeDefinition $src -OutputAssembly $dest -OutputType ConsoleApplication
    $script:GhStandin = $dest
    return $dest
}

function ConvertTo-WindowsArg {
    param([string]$Text)
    if ($null -eq $Text -or $Text.Length -eq 0) { return '""' }
    if ($Text -notmatch '[\s"]') { return $Text }
    $sb = New-Object System.Text.StringBuilder
    [void]$sb.Append('"')
    $pending = 0
    foreach ($ch in $Text.ToCharArray()) {
        if ($ch -eq '\') {
            $pending++
            continue
        }
        if ($ch -eq '"') {
            [void]$sb.Append(('\' * (($pending * 2) + 1)))
            [void]$sb.Append('"')
            $pending = 0
            continue
        }
        if ($pending -gt 0) {
            [void]$sb.Append(('\' * $pending))
            $pending = 0
        }
        [void]$sb.Append($ch)
    }
    if ($pending -gt 0) { [void]$sb.Append(('\' * ($pending * 2))) }
    [void]$sb.Append('"')
    return $sb.ToString()
}

function Test-PathLeaves {
    param([string]$Root, [string]$Relative)
    if ([string]::IsNullOrEmpty($Relative)) { return $true }
    foreach ($seg in ($Relative -split '[\\/]')) {
        if ($seg -eq '..') { return $true }
    }
    if ([IO.Path]::IsPathRooted($Relative)) { return $true }
    $rootFull = [IO.Path]::GetFullPath($Root)
    $full = [IO.Path]::GetFullPath((Join-Path $Root $Relative))
    $prefix = $rootFull.TrimEnd('\') + '\'
    if ($full.StartsWith($prefix, [StringComparison]::OrdinalIgnoreCase)) { return $false }
    if ($full.TrimEnd('\') -eq $rootFull.TrimEnd('\')) { return $false }
    return $true
}

function Start-Checked {
    param(
        [string]$ScriptPath,
        [string[]]$ArgList,
        [string]$OutFile,
        [string]$ErrFile,
        [string]$Feed,
        [string]$WorkDir,
        [string]$ChildPath
    )
    $psi = New-Object System.Diagnostics.ProcessStartInfo
    $psi.FileName = $script:HostExe
    $psi.UseShellExecute = $false
    $psi.RedirectStandardOutput = $true
    $psi.RedirectStandardError = $true
    $psi.CreateNoWindow = $true
    if ($Feed) { $psi.RedirectStandardInput = $true }
    if ($WorkDir) { $psi.WorkingDirectory = $WorkDir }
    $parts = New-Object System.Collections.Generic.List[string]
    [void]$parts.Add('-NoProfile')
    [void]$parts.Add('-File')
    [void]$parts.Add((ConvertTo-WindowsArg $ScriptPath))
    foreach ($a in $ArgList) { [void]$parts.Add((ConvertTo-WindowsArg $a)) }
    $psi.Arguments = ($parts -join ' ')
    if ($ChildPath) {
        $psi.EnvironmentVariables['Path'] = $ChildPath
    }
    $oldInput = $null
    if ($Feed) {
        $oldInput = [Console]::InputEncoding
        [Console]::InputEncoding = New-Object System.Text.UTF8Encoding $false
    }
    try {
        $proc = New-Object System.Diagnostics.Process
        $proc.StartInfo = $psi
        [void]$proc.Start()
        $outTask = $proc.StandardOutput.ReadToEndAsync()
        $errTask = $proc.StandardError.ReadToEndAsync()
        if ($Feed) {
            $bytes = [IO.File]::ReadAllBytes($Feed)
            $proc.StandardInput.BaseStream.Write($bytes, 0, $bytes.Length)
            $proc.StandardInput.Close()
        }
        [void]$proc.WaitForExit()
        $utf8 = New-Object System.Text.UTF8Encoding $false
        [IO.File]::WriteAllText($OutFile, $outTask.Result, $utf8)
        [IO.File]::WriteAllText($ErrFile, $errTask.Result, $utf8)
        return $proc.ExitCode
    } finally {
        if ($null -ne $oldInput) { [Console]::InputEncoding = $oldInput }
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
        if ($idx -lt 1) {
            $map['__bad'] = $line
            continue
        }
        $key = $line.Substring(0, $idx)
        $val = $line.Substring($idx + 1)
        if ($val.StartsWith(' ')) { $val = $val.Substring(1) }
        $repeat = @('file-contains','file-lacks','stdout-contains','stdout-lacks','stderr-lacks')
        if (($repeat -contains $key) -and $map.ContainsKey($key)) {
            $map[$key] = @($map[$key]) + $val
        } else {
            $map[$key] = $val
        }
    }
    if ($map.Count -gt 0) { $cases += ,$map }
    return ,$cases
}

function Get-FixtureBody {
    param([string]$Name)
    $path = Join-Path $checks 'fixtures.txt'
    if (-not (Test-Path -LiteralPath $path -PathType Leaf)) { return $null }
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
                if (Test-PathLeaves $Root $name) {
                    Fail-Run "path leaves the work directory: $name"
                }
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
        if (-not $map.ContainsKey('name') -or [string]::IsNullOrEmpty([string]$map['name'])) {
            Fail-Run 'case missing name'
        }
        $name = $map['name']
        if ($map.ContainsKey('flavour') -and $map['flavour'] -eq 'bash') {
            Write-Host "SKIP $name"
            continue
        }
        if ($map.ContainsKey('__bad')) {
            [Console]::Error.WriteLine("FAIL $name unknown field $($map['__bad'])")
            $failed++
            continue
        }
        $known = @('name','args','exit','stdout','stdout-contains','stdout-lacks','stderr-contains','stderr-lacks','stderr-prefix','start','stdin','start-file','stdin-file','file-contains','file-lacks','body','file','result','flavour','readonly','gh-exit','gh-stdout','gh-stderr','gh-stub','script','diff-file')
        $unknown = @($map.Keys | Where-Object { $known -notcontains $_ })
        if ($unknown.Count -gt 0) {
            [Console]::Error.WriteLine("FAIL $name unknown field $($unknown -join ',')")
            $failed++
            continue
        }
        $exitText = [string]$map['exit']
        if (-not $map.ContainsKey('exit') -or $exitText.Length -eq 0) {
            [Console]::Error.WriteLine("FAIL $name missing exit")
            $failed++
            continue
        }
        if ($exitText -notmatch '^[0-9]+$') {
            [Console]::Error.WriteLine("FAIL $name exit not numeric")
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
        $filesRoot = Join-Path $checks 'files'
        $leaves = $false
        if (-not [string]::IsNullOrEmpty([string]$name) -and (Test-PathLeaves $work $name)) { $leaves = $true }
        if ($map.ContainsKey('start-file') -and -not [string]::IsNullOrEmpty([string]$map['start-file']) -and (Test-PathLeaves $filesRoot $map['start-file'])) { $leaves = $true }
        if ($map.ContainsKey('stdin-file') -and -not [string]::IsNullOrEmpty([string]$map['stdin-file']) -and (Test-PathLeaves $filesRoot $map['stdin-file'])) { $leaves = $true }
        if ($map.ContainsKey('result') -and -not [string]::IsNullOrEmpty([string]$map['result']) -and (Test-PathLeaves $filesRoot $map['result'])) { $leaves = $true }
        if ($map.ContainsKey('diff-file') -and -not [string]::IsNullOrEmpty([string]$map['diff-file']) -and (Test-PathLeaves $work $map['diff-file'])) { $leaves = $true }
        if ($leaves) {
            [Console]::Error.WriteLine("FAIL $name path leaves the work directory")
            $failed++
            continue
        }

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
        } elseif ($map.ContainsKey('start-file') -and -not [string]::IsNullOrEmpty([string]$map['start-file'])) {
            $startPath = Join-Path $checks (Join-Path 'files' $map['start-file'])
            if (-not (Test-Path -LiteralPath $startPath -PathType Leaf)) {
                [Console]::Error.WriteLine("FAIL $name missing section $($map['start-file'])")
                $failed++
                continue
            }
            [IO.File]::Copy($startPath, $dest)
        }
        if ($map.ContainsKey('readonly') -and $map['readonly'] -eq 'yes' -and (Test-Path -LiteralPath $dest)) {
            $item = Get-Item -LiteralPath $dest
            $item.Attributes = $item.Attributes -bor [IO.FileAttributes]::ReadOnly
        }
        $before = $null
        if (Test-Path -LiteralPath $dest) { $before = [IO.File]::ReadAllBytes($dest) }

        $stubDir = $null
        $ghCmdOnly = $map.ContainsKey('gh-stub') -and $map['gh-stub'] -eq 'cmd'
        $ghSet = $map.ContainsKey('gh-exit') -or $map.ContainsKey('gh-stdout') -or $map.ContainsKey('gh-stderr') -or $ghCmdOnly
        if ($ghSet) {
            $stubDir = Join-Path $work "gh-$name"
            New-Item -ItemType Directory -Path $stubDir | Out-Null
            $ghOut = ''
            $ghErr = ''
            $ghCode = '0'
            if ($map.ContainsKey('gh-stdout')) { $ghOut = $map['gh-stdout'] }
            if ($map.ContainsKey('gh-stderr')) { $ghErr = $map['gh-stderr'] }
            if ($map.ContainsKey('gh-exit')) { $ghCode = $map['gh-exit'] }
            [IO.File]::WriteAllText((Join-Path $stubDir 'out'), ($ghOut + "`n"), $utf8)
            [IO.File]::WriteAllText((Join-Path $stubDir 'err'), ($ghErr + "`n"), $utf8)
            [IO.File]::WriteAllText((Join-Path $stubDir 'code'), ($ghCode + "`n"), $utf8)
            if ($ghCmdOnly) {
                New-GhCmd $stubDir
            } else {
                Copy-Item -LiteralPath (Get-GhStandin) -Destination (Join-Path $stubDir 'gh.exe')
            }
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
        if ($map.ContainsKey('diff-file') -and -not [string]::IsNullOrEmpty([string]$map['diff-file'])) {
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
        } elseif ($map.ContainsKey('stdin-file') -and -not [string]::IsNullOrEmpty([string]$map['stdin-file'])) {
            $feed = Join-Path $checks (Join-Path 'files' $map['stdin-file'])
            if (-not (Test-Path -LiteralPath $feed -PathType Leaf)) {
                [Console]::Error.WriteLine("FAIL $name missing section $($map['stdin-file'])")
                $failed++
                continue
            }
        }
        $childPath = $null
        if ($stubDir) {
            if ($ghCmdOnly) { $childPath = $stubDir } else { $childPath = "$stubDir;$env:PATH" }
        }
        $workDir = $null
        if ($map.ContainsKey('diff-file') -and -not [string]::IsNullOrEmpty([string]$map['diff-file'])) { $workDir = $work }
        Trace-Run $name
        $rc = Start-Checked -ScriptPath $scriptPath -ArgList $argList -OutFile $outFile -ErrFile $errFile -Feed $feed -WorkDir $workDir -ChildPath $childPath
        if (Test-Path -LiteralPath $dest) {
            $item = Get-Item -LiteralPath $dest
            if ($item.Attributes -band [IO.FileAttributes]::ReadOnly) {
                $item.Attributes = $item.Attributes -bxor [IO.FileAttributes]::ReadOnly
            }
        }

        $mismatch = ''
        if ($rc -ne [int]$map['exit']) { $mismatch = "exit $rc expected $($map['exit'])" }
        if ($rc -eq 0 -and $ghSet) {
            $argsPath = Join-Path $stubDir 'args'
            $argsText = ''
            if (Test-Path -LiteralPath $argsPath) { $argsText = ([IO.File]::ReadAllText($argsPath)).Trim() }
            if ([string]::IsNullOrWhiteSpace($argsText)) { $mismatch += ' gh arguments' }
        }
        $actualOut = ([IO.File]::ReadAllText($outFile)).TrimEnd("`r","`n")
        $actualErr = ([IO.File]::ReadAllText($errFile)).TrimEnd("`r","`n")
        if ($map.ContainsKey('stdout') -and $actualOut -cne $map['stdout']) {
            $mismatch += " stdout [$actualOut]"
        }
        if ($map.ContainsKey('stdout-contains')) {
            foreach ($needle in @($map['stdout-contains'])) {
                if (-not $actualOut.Contains([string]$needle)) { $mismatch += ' stdout-contains' }
            }
        }
        if ($map.ContainsKey('stdout-lacks')) {
            foreach ($needle in @($map['stdout-lacks'])) {
                if ($actualOut.Contains([string]$needle)) { $mismatch += ' stdout-lacks' }
            }
        }
        if ($map.ContainsKey('stderr-contains') -and -not $actualErr.Contains($map['stderr-contains'])) {
            $mismatch += " stderr [$actualErr]"
        }
        if ($map.ContainsKey('stderr-lacks')) {
            foreach ($needle in @($map['stderr-lacks'])) {
                if ($actualErr.Contains([string]$needle)) { $mismatch += ' stderr-lacks' }
            }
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
                $expectPath = $null
                if ($map.ContainsKey('result')) {
                    $expectPath = Join-Path $checks (Join-Path 'files' $map['result'])
                }
                if ($map.ContainsKey('result') -and (Test-Path -LiteralPath $dest) -and (Test-Path -LiteralPath $expectPath -PathType Leaf)) {
                    $expect = [IO.File]::ReadAllBytes($expectPath)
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
        if ($map.ContainsKey('file-contains') -or $map.ContainsKey('file-lacks')) {
            $storeText = ''
            if (Test-Path -LiteralPath $dest) {
                $storeText = [IO.File]::ReadAllText($dest)
            }
            if ($map.ContainsKey('file-contains')) {
                foreach ($needle in @($map['file-contains'])) {
                    if (-not $storeText.Contains([string]$needle)) { $mismatch += ' file-contains' }
                }
            }
            if ($map.ContainsKey('file-lacks')) {
                foreach ($needle in @($map['file-lacks'])) {
                    if ($storeText.Contains([string]$needle)) { $mismatch += ' file-lacks' }
                }
            }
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
