# Locate finding comments, or create or edit one of them.
# The REST comment id is the issuecomment number in the comment url.
# gh's comments[].id is a node id, and the PATCH path does not accept it.
# Input is --repo owner/name, and either --pr to list, --pr and --body-file
# to create, or --comment-id and --body-file to edit. tron and troff turn
# tracing on and off. Switches are case-insensitive. Output is gh's text
# on stdout and exit 0. A bad argument or a gh failure writes
# z390-findings-manager: on stderr and exits 8.
# It reads the body file when creating or editing, and it runs gh. It does
# not change the caller's directory.
# It checks the switches, chooses list, create, or edit, runs gh, and
# prints gh's text.

# ErrorActionPreference continues the script after an error.
$ErrorActionPreference = 'Continue'

# Report an error and stop.
# Input is Message. Output is z390-findings-manager: and the message on
# stderr, and exit 8. It has no side effects.
# It writes the line and exits.
function Fail-Run {
    param([string]$Message)
    [Console]::Error.WriteLine("z390-findings-manager: $Message")
    exit 8
}

# Compare one argument with a switch name, ignoring case.
# Input is Arg and Name. Output is true when they match, otherwise false.
# It has no side effects.
# It uses an ordinal ignore-case comparison.
function Test-Switch {
    param([string]$Arg, [string]$Name)
    return $Arg.Equals($Name, [System.StringComparison]::OrdinalIgnoreCase)
}

# Write a trace line when tracing is on.
# Input is Message. Output is z390-findings-manager: trace and that text
# on stderr when $script:Trace is true, and nothing when it is false. It
# has no side effects.
# It tests the flag and writes the line.
function Trace-Run {
    param([string]$Message)
    if ($script:Trace) {
        [Console]::Error.WriteLine("z390-findings-manager: trace $Message")
    }
}

# Quote one argument for a Windows process command line.
# Input is Text. Output is the quoted text. An empty value becomes "".
# It has no side effects.
# Local sb is the builder. pending counts backslashes that are still to be written.
# A value with no space or quote is returned unchanged. Otherwise it wraps
# the value in quotes and doubles backslashes that precede a quote.
function ConvertTo-WindowsArg {
    param([string]$Text)
    if ($null -eq $Text -or $Text.Length -eq 0) { return '""' }
    if ($Text -notmatch '[\s"]') { return $Text }
    $sb = New-Object System.Text.StringBuilder
    [void]$sb.Append('"')
    $pending = 0
    # ch is one character of Text.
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

# Run gh and return its stdout.
# Input is GhArgs, the gh command words. Output is gh's stdout with a
# trailing line ending removed. A missing gh, a start failure, or a
# nonzero exit writes z390-findings-manager: on stderr and exits 8.
# It does not change the caller's directory.
# Locals are gh, psi, parts, proc, outTask, errTask, code, stdout, stderr, and shown.
# It finds gh.exe, starts it with quoted arguments, and returns stdout when the exit is 0.
function Invoke-Gh {
    param([string[]]$GhArgs)
    # Find gh.exe, or stop when it is not on the path.
    $gh = Get-Command -Name gh.exe -CommandType Application -ErrorAction SilentlyContinue | Select-Object -First 1
    if ($null -eq $gh) { Fail-Run 'gh failed to start: gh not found' }
    # Start gh with quoted arguments and capture stdout and stderr.
    $psi = New-Object System.Diagnostics.ProcessStartInfo
    $psi.UseShellExecute = $false
    $psi.RedirectStandardOutput = $true
    $psi.RedirectStandardError = $true
    $psi.CreateNoWindow = $true
    $psi.FileName = $gh.Source
    $parts = New-Object System.Collections.Generic.List[string]
    # arg is one gh argument.
    foreach ($arg in $GhArgs) { [void]$parts.Add((ConvertTo-WindowsArg $arg)) }
    $psi.Arguments = ($parts -join ' ')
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
        # A nonzero exit writes gh's command and streams, then exits 8. A zero exit returns stdout.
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

# Take the value that follows a switch.
# Input is Flag, the switch name, and Index, its position in $script:ArgList.
# Output is the following argument. It calls Fail-Run, which exits 8, when
# that argument is missing. It has no other side effects.
# It reads the next entry of $script:ArgList.
function Take-Value {
    param([string]$Flag, [int]$Index)
    if (($Index + 1) -ge $script:ArgList.Count -or [string]::IsNullOrEmpty($script:ArgList[$Index + 1])) {
        Fail-Run "unusable arguments: $Flag needs a value"
    }
    return $script:ArgList[$Index + 1]
}

# True after tron until troff. ArgList is the script's arguments.
$script:Trace = $false
$script:ArgList = @($args)
# The repository owner/name, the pull request number, the REST comment id, and the body file path.
$repo = ''
$pr = ''
$commentId = ''
$bodyFile = ''
# Index into ArgList.
$i = 0
# Read the switches into repo, pr, commentId, and bodyFile.
while ($i -lt $script:ArgList.Count) {
    # flag is one script argument.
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
# The owner and the repository name taken from repo.
$repoParts = $repo.Split('/')
if ($repoParts.Count -ne 2 -or [string]::IsNullOrEmpty($repoParts[0]) -or [string]::IsNullOrEmpty($repoParts[1])) {
    Fail-Run 'unusable arguments: --repo must be owner/repo'
}

# list, create, or edit, chosen from which switches were set.
# mode is list, create, or edit, chosen from the switches.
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

# jq program that keeps finding comments and takes the REST id from the comment url.
$filter = @'
[.comments[]? | . as $c | ($c.body // "") as $b | ($b | split("\n")) as $lines | select(($lines[0] | startswith("Key: ")) and (($lines[1] // "") | test("^Status: (Open|Resolved)\r?$"))) | {id: ($c.url | split("issuecomment-") | last), key: ($lines[0][5:] | sub("\r$"; "")), status: ($lines[1] | sub("^Status: "; "") | sub("\r$"; "")), body: $b}]
'@.Trim()

Trace-Run $mode
# gh's stdout for the chosen mode.
$stdout = ''
# Run gh for list, create, or edit, and stop when it returns no usable text.
# Run gh for list, create, or edit.
# Input is none. It reads mode, pr, repo, bodyFile, and commentId. Output is
# none. It sets stdout. It runs gh. It has no other side effects.
# It calls Invoke-Gh for the chosen mode and stops when gh returns no usable text.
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
