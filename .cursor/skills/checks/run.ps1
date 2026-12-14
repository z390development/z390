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
    param([string]$Dir)
    $src = @'
using System;
using System.IO;
using System.Reflection;
class FakeGh {
    static int Main() {
        string dir = Path.GetDirectoryName(Assembly.GetExecutingAssembly().Location);
        Console.Out.Write(File.ReadAllText(Path.Combine(dir, "out")));
        Console.Error.Write(File.ReadAllText(Path.Combine(dir, "err")));
        string codeText = File.ReadAllText(Path.Combine(dir, "code")).Trim();
        int code;
        if (!int.TryParse(codeText, out code)) return 1;
        return code;
    }
}
'@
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
    $ps = Get-Command -Name powershell.exe -CommandType Application | Select-Object -First 1
    if ($null -eq $ps) { Fail-Run 'powershell.exe not found' }
    $psi = New-Object System.Diagnostics.ProcessStartInfo
    $psi.FileName = $ps.Source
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
        if ($idx -lt 1) { return $null }
        $key = $line.Substring(0, $idx)
        $val = $line.Substring($idx + 1)
        if ($val.StartsWith(' ')) { $val = $val.Substring(1) }
        if (($key -eq 'file-contains' -or $key -eq 'file-lacks') -and $map.ContainsKey($key)) {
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
        if (-not $map.ContainsKey('name')) {
            [Console]::Error.WriteLine('FAIL case missing name')
            $failed++
            continue
        }
        $name = $map['name']
        $known = @('name','args','exit','stdout','stdout-contains','stderr-contains','stderr-prefix','start','stdin','start-file','stdin-file','file-contains','file-lacks','body','file','result','flavour','readonly','gh-exit','gh-stdout','gh-stderr','script','diff-file')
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
        $filesRoot = Join-Path $checks 'files'
        $leaves = (Test-PathLeaves $work $name)
        if ($map.ContainsKey('start-file') -and (Test-PathLeaves $filesRoot $map['start-file'])) { $leaves = $true }
        if ($map.ContainsKey('stdin-file') -and (Test-PathLeaves $filesRoot $map['stdin-file'])) { $leaves = $true }
        if ($map.ContainsKey('result') -and (Test-PathLeaves $filesRoot $map['result'])) { $leaves = $true }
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
        } elseif ($map.ContainsKey('start-file')) {
            [IO.File]::Copy((Join-Path $checks (Join-Path 'files' $map['start-file'])), $dest)
        }
        if ($map.ContainsKey('readonly') -and $map['readonly'] -eq 'yes' -and (Test-Path -LiteralPath $dest)) {
            $item = Get-Item -LiteralPath $dest
            $item.Attributes = $item.Attributes -bor [IO.FileAttributes]::ReadOnly
        }
        $before = $null
        if (Test-Path -LiteralPath $dest) { $before = [IO.File]::ReadAllBytes($dest) }

        $stubDir = $null
        $ghSet = $map.ContainsKey('gh-exit') -or $map.ContainsKey('gh-stdout') -or $map.ContainsKey('gh-stderr')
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
            New-GhExe $stubDir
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
        $childPath = $null
        if ($stubDir) { $childPath = "$stubDir;$env:PATH" }
        $workDir = $null
        if ($map.ContainsKey('diff-file')) { $workDir = $work }
        $rc = Start-Checked -ScriptPath $scriptPath -ArgList $argList -OutFile $outFile -ErrFile $errFile -Feed $feed -WorkDir $workDir -ChildPath $childPath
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
