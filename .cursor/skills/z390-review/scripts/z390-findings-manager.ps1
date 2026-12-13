# Locate finding comments, or create or edit one of them.
# The REST comment id is the issuecomment number in the comment url.
# gh's comments[].id is a node id, and the PATCH path does not accept it.

$ErrorActionPreference = 'Continue'

function Fail-Run {
    param([string]$Message, [int]$Code = 8)
    [Console]::Error.WriteLine("z390-findings-manager: $Message")
    exit $Code
}

function Invoke-Gh {
    param([string[]]$GhArgs)
    $outFile = [System.IO.Path]::GetTempFileName()
    $errFile = [System.IO.Path]::GetTempFileName()
    try {
        $proc = Start-Process -FilePath 'gh' -ArgumentList $GhArgs -Wait -NoNewWindow -PassThru -RedirectStandardOutput $outFile -RedirectStandardError $errFile
        $code = $proc.ExitCode
        if ($null -eq $code) { $code = 1 }
        $stdout = [System.IO.File]::ReadAllText($outFile)
        $stderr = [System.IO.File]::ReadAllText($errFile)
        if ($code -ne 0) {
            $shown = @()
            foreach ($arg in $GhArgs) {
                $display = $arg.Replace('\"', '"')
                if ($display -match '\s') { $shown += "'$display'" } else { $shown += $display }
            }
            [Console]::Error.WriteLine("z390-findings-manager: gh failed (exit ${code}): gh $($shown -join ' ')")
            if ($stdout) { [Console]::Error.WriteLine($stdout.TrimEnd("`r", "`n")) }
            if ($stderr) { [Console]::Error.WriteLine($stderr.TrimEnd("`r", "`n")) }
            exit 8
        }
        return $stdout.TrimEnd("`r", "`n")
    } catch {
        Fail-Run "gh failed to start: $($_.Exception.Message)"
    } finally {
        Remove-Item -LiteralPath $outFile, $errFile -Force -ErrorAction SilentlyContinue
    }
}

function Take-Value {
    param([string]$Flag, [int]$Index)
    if (($Index + 1) -ge $script:ArgList.Count -or [string]::IsNullOrEmpty($script:ArgList[$Index + 1])) {
        Fail-Run "unusable arguments: $Flag needs a value"
    }
    return $script:ArgList[$Index + 1]
}

$script:ArgList = @($args)
$repo = ''
$pr = ''
$commentId = ''
$bodyFile = ''
$i = 0
while ($i -lt $script:ArgList.Count) {
    $flag = $script:ArgList[$i]
    switch ($flag) {
        '--repo' { $repo = Take-Value '--repo' $i; $i += 2 }
        '--pr' { $pr = Take-Value '--pr' $i; $i += 2 }
        '--comment-id' { $commentId = Take-Value '--comment-id' $i; $i += 2 }
        '--body-file' { $bodyFile = Take-Value '--body-file' $i; $i += 2 }
        default { Fail-Run "unusable arguments: $flag" }
    }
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

$stdout = ''
try {
    switch ($mode) {
        'list' {
            $stdout = Invoke-Gh @('pr', 'view', $pr, '--repo', $repo, '--json', 'comments', '--jq', ($filter.Replace('"', '\"')))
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
