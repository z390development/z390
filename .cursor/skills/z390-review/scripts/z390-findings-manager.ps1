# Locate finding comments, or create or edit one of them.
# The REST comment id is the issuecomment number in the comment url.
# gh's comments[].id is a node id, and the PATCH path does not accept it.

$ErrorActionPreference = 'Continue'

function Fail-Run {
    param([string]$Message, [int]$Code = 8)
    [Console]::Error.WriteLine("z390-findings-manager: $Message")
    exit $Code
}

function Test-Switch {
    param([string]$Arg, [string]$Name)
    return $Arg.Equals($Name, [System.StringComparison]::OrdinalIgnoreCase)
}

function Trace-Run {
    param([string]$Message)
    if ($script:Trace) {
        [Console]::Error.WriteLine("z390-findings-manager: trace $Message")
    }
}

function ConvertTo-CmdArg {
    param([string]$Text)
    if ($null -eq $Text) { $Text = '' }
    $inner = $Text.Replace('%', '%%').Replace('"', '""')
    return '"' + $inner + '"'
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

function Invoke-Gh {
    param([string[]]$GhArgs)
    $gh = Get-Command -Name gh -CommandType Application -ErrorAction SilentlyContinue | Select-Object -First 1
    if ($null -eq $gh) { Fail-Run 'gh failed to start: gh not found' }
    $psi = New-Object System.Diagnostics.ProcessStartInfo
    $psi.UseShellExecute = $false
    $psi.RedirectStandardOutput = $true
    $psi.RedirectStandardError = $true
    $psi.CreateNoWindow = $true
    $parts = New-Object System.Collections.Generic.List[string]
    $ext = [IO.Path]::GetExtension($gh.Source)
    if ($ext.Equals('.cmd', [StringComparison]::OrdinalIgnoreCase) -or $ext.Equals('.bat', [StringComparison]::OrdinalIgnoreCase)) {
        $cmdTokens = New-Object System.Collections.Generic.List[string]
        [void]$cmdTokens.Add((ConvertTo-CmdArg $gh.Source))
        foreach ($arg in $GhArgs) { [void]$cmdTokens.Add((ConvertTo-CmdArg $arg)) }
        $psi.FileName = $env:ComSpec
        $psi.Arguments = '/d /s /c " ' + ($cmdTokens -join ' ') + ' "'
    } else {
        $psi.FileName = $gh.Source
        foreach ($arg in $GhArgs) { [void]$parts.Add((ConvertTo-WindowsArg $arg)) }
        $psi.Arguments = ($parts -join ' ')
    }
    try {
        $proc = New-Object System.Diagnostics.Process
        $proc.StartInfo = $psi
        [void]$proc.Start()
        $outTask = $proc.StandardOutput.ReadToEndAsync()
        $errTask = $proc.StandardError.ReadToEndAsync()
        $proc.WaitForExit()
        $code = $proc.ExitCode
        if ($null -eq $code) { $code = 1 }
        $stdout = $outTask.Result
        $stderr = $errTask.Result
        if ($code -ne 0) {
            $shown = @()
            foreach ($arg in $GhArgs) {
                if ($arg -match '\s') { $shown += "'$arg'" } else { $shown += $arg }
            }
            [Console]::Error.WriteLine("z390-findings-manager: gh failed (exit ${code}): gh $($shown -join ' ')")
            if ($stdout) { [Console]::Error.WriteLine($stdout.TrimEnd("`r", "`n")) }
            if ($stderr) { [Console]::Error.WriteLine($stderr.TrimEnd("`r", "`n")) }
            exit 8
        }
        return $stdout.TrimEnd("`r", "`n")
    } catch {
        Fail-Run "gh failed to start: $($_.Exception.Message)"
    }
}

function Take-Value {
    param([string]$Flag, [int]$Index)
    if (($Index + 1) -ge $script:ArgList.Count -or [string]::IsNullOrEmpty($script:ArgList[$Index + 1])) {
        Fail-Run "unusable arguments: $Flag needs a value"
    }
    return $script:ArgList[$Index + 1]
}

$script:Trace = $false
$script:ArgList = @($args)
$repo = ''
$pr = ''
$commentId = ''
$bodyFile = ''
$i = 0
while ($i -lt $script:ArgList.Count) {
    $flag = [string]$script:ArgList[$i]
    if (Test-Switch $flag 'tron') {
        $script:Trace = $true
        $i += 1
        continue
    }
    if (Test-Switch $flag 'troff') {
        $script:Trace = $false
        $i += 1
        continue
    }
    if (Test-Switch $flag '--repo') {
        $repo = Take-Value '--repo' $i
        $i += 2
        continue
    }
    if (Test-Switch $flag '--pr') {
        $pr = Take-Value '--pr' $i
        $i += 2
        continue
    }
    if (Test-Switch $flag '--comment-id') {
        $commentId = Take-Value '--comment-id' $i
        $i += 2
        continue
    }
    if (Test-Switch $flag '--body-file') {
        $bodyFile = Take-Value '--body-file' $i
        $i += 2
        continue
    }
    Fail-Run "unusable arguments: $flag"
}

if ([string]::IsNullOrEmpty($repo)) {
    Fail-Run 'unusable arguments: --repo is required'
}
$repoParts = $repo.Split('/')
if ($repoParts.Count -ne 2 -or [string]::IsNullOrEmpty($repoParts[0]) -or [string]::IsNullOrEmpty($repoParts[1])) {
    Fail-Run 'unusable arguments: --repo must be owner/repo'
}

$mode = ''
if ($bodyFile -and $commentId -and -not $pr) {
    $mode = 'edit'
} elseif ($bodyFile -and $pr -and -not $commentId) {
    $mode = 'create'
} elseif ($pr -and -not $bodyFile -and -not $commentId) {
    $mode = 'list'
} else {
    Fail-Run 'unusable arguments: use --repo and --pr to locate, add --body-file to create, or use --repo, --comment-id, and --body-file to edit'
}

if ($mode -eq 'edit' -and $commentId -notmatch '^[0-9]+$') {
    Fail-Run 'unusable arguments: --comment-id must be the comment id the script prints'
}

if ($mode -ne 'list' -and -not (Test-Path -LiteralPath $bodyFile -PathType Leaf)) {
    Fail-Run "body file cannot be read: $bodyFile"
}

$filter = @'
[.comments[]? | . as $c | ($c.body // "") as $b | ($b | split("\n")) as $lines | select(($lines[0] | startswith("Key: ")) and (($lines[1] // "") | test("^Status: (Open|Resolved)\r?$"))) | {id: ($c.url | split("issuecomment-") | last), key: ($lines[0][5:] | sub("\r$"; "")), status: ($lines[1] | sub("^Status: "; "") | sub("\r$"; "")), body: $b}]
'@.Trim()

Trace-Run $mode
$stdout = ''
try {
    switch ($mode) {
        'list' {
            $stdout = Invoke-Gh @('pr', 'view', $pr, '--repo', $repo, '--json', 'comments', '--jq', $filter)
            if ([string]::IsNullOrWhiteSpace($stdout)) {
                Fail-Run 'gh returned no comment list'
            }
        }
        'create' {
            $stdout = Invoke-Gh @('pr', 'comment', $pr, '--repo', $repo, '--body-file', $bodyFile)
            if ([string]::IsNullOrWhiteSpace($stdout)) {
                Fail-Run 'gh returned no comment URL'
            }
        }
        'edit' {
            $stdout = Invoke-Gh @('api', '--method', 'PATCH', "repos/$repo/issues/comments/$commentId", '-F', "body=@$bodyFile", '--jq', '.html_url')
            if ([string]::IsNullOrWhiteSpace($stdout) -or $stdout.Trim() -eq 'null') {
                Fail-Run 'gh returned no comment URL'
            }
        }
    }
} catch {
    Fail-Run "gh failed to start: $($_.Exception.Message)"
}

[Console]::Out.WriteLine($stdout.TrimEnd("`r", "`n"))
exit 0
