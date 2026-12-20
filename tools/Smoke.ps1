#requires -Version 7.0
[CmdletBinding()]
param([Parameter(Mandatory)][string]$Exe)

Set-StrictMode -Version Latest
$ErrorActionPreference = 'Stop'
$root = [IO.Path]::GetFullPath((Join-Path $PSScriptRoot '..'))
$executable = (Get-Item -LiteralPath $Exe).FullName
$utf8 = [Text.UTF8Encoding]::new($false, $true)

function Assert-Result([bool]$Condition, [string]$Message) {
    if (-not $Condition) { throw $Message }
}

function Write-Json([string]$Path, $Value) {
    [IO.File]::WriteAllText($Path, (ConvertTo-Json -InputObject $Value -Depth 64 -Compress), $utf8)
}

function Read-Json([string]$Text) {
    ConvertFrom-Json -InputObject $Text -Depth 64 -AsHashtable -NoEnumerate
}

function Start-Ametsuchi([string[]]$Arguments) {
    $start = [Diagnostics.ProcessStartInfo]::new()
    $start.FileName = $executable
    $start.WorkingDirectory = $root
    $start.UseShellExecute = $false
    $start.CreateNoWindow = $true
    $start.RedirectStandardInput = $true
    $start.RedirectStandardOutput = $true
    $start.RedirectStandardError = $true
    $start.StandardInputEncoding = $utf8
    $start.StandardOutputEncoding = $utf8
    $start.StandardErrorEncoding = $utf8
    foreach ($argument in $Arguments) { $start.ArgumentList.Add($argument) }
    $process = [Diagnostics.Process]::Start($start)
    $process.StandardInput.NewLine = "`n"
    $process
}

function Close-Ametsuchi([Diagnostics.Process]$Process) {
    try {
        if (-not $Process.HasExited) {
            $Process.Kill()
            [void]$Process.WaitForExit(5000)
        }
    } finally {
        $Process.Dispose()
    }
}

function Invoke-Ametsuchi([string[]]$Arguments, [string]$InputText = '', [switch]$Reject) {
    $process = Start-Ametsuchi $Arguments
    try {
        $stdout = $process.StandardOutput.ReadToEndAsync()
        $stderr = $process.StandardError.ReadToEndAsync()
        if ($InputText) { $process.StandardInput.Write($InputText) }
        $process.StandardInput.Close()
        Assert-Result ($process.WaitForExit(30000)) "ametsuchi $($Arguments[0]) timed out."
        $output = $stdout.GetAwaiter().GetResult()
        $diagnostic = $stderr.GetAwaiter().GetResult()
        if ($Reject) {
            Assert-Result ($process.ExitCode -ne 0 -and $diagnostic.Trim() -and -not $output.Trim()) `
                "Expected $($Arguments[0]) to fail with a diagnostic. Exit $($process.ExitCode). $output $diagnostic"
        } else {
            Assert-Result ($process.ExitCode -eq 0) "ametsuchi $($Arguments[0]) exited $($process.ExitCode). $diagnostic"
            $output
        }
    } finally {
        Close-Ametsuchi $process
    }
}

function Read-ReviewPacket([string]$Path) {
    $html = [IO.File]::ReadAllText($Path, $utf8)
    $packet = [regex]::Match($html, '(?m)^const packet = JSON\.parse\(([^\r\n]+)\);\r?$')
    Assert-Result ($packet.Success -and -not $html.Contains('__AMETSUCHI_DATA__')) 'Review HTML is missing its world packet.'
    Assert-Result (-not $html.Contains('<!--ametsuchi-smoke-marker')) 'Review data contained a literal HTML delimiter.'
    Read-Json (Read-Json $packet.Groups[1].Value)
}

function Send-Mcp([Diagnostics.Process]$Process, $Message) {
    $Process.StandardInput.WriteLine((ConvertTo-Json -InputObject $Message -Depth 64 -Compress))
    $Process.StandardInput.Flush()
}

function Invoke-Mcp([Diagnostics.Process]$Process, $Id, [string]$Method, [hashtable]$Params = @{}, [switch]$Legacy) {
    if (-not $Legacy) {
        $Params = $Params.Clone()
        $Params['_meta'] = @{
            'io.modelcontextprotocol/protocolVersion' = '2026-07-28'
            'io.modelcontextprotocol/clientCapabilities' = @{}
        }
    }
    Send-Mcp $Process @{ jsonrpc = '2.0'; id = $Id; method = $Method; params = $Params }
    $waiting = $Process.StandardOutput.ReadLineAsync()
    Assert-Result ($waiting.Wait(10000)) "MCP did not answer $Method."
    $line = $waiting.GetAwaiter().GetResult()
    Assert-Result ($null -ne $line) "MCP closed its output during $Method."
    $reply = Read-Json $line
    Assert-Result ($reply['jsonrpc'] -ceq '2.0' -and $reply['id'] -ceq $Id) "Unexpected MCP response to $Method. $line"
    $reply
}

function Test-Mcp([string]$World, [string]$Revision, [string]$NewRevision, [hashtable]$Box, [object[]]$Edits) {
    $process = Start-Ametsuchi @('mcp', $World)
    try {
        $stderr = $process.StandardError.ReadToEndAsync()
        $discovery = (Invoke-Mcp $process 1 'server/discover')['result']
        Assert-Result ($discovery['supportedVersions'] -contains '2026-07-28') 'MCP did not advertise the current protocol.'
        $catalogue = (Invoke-Mcp $process 2 'tools/list')['result']['tools']
        $names = @($catalogue | ForEach-Object { $_['name'] })
        Assert-Result ($names -contains 'preview_edits' -and $names -contains 'query' -and $names -notcontains 'apply') `
            'MCP tool catalogue is missing proposal or query tools, or allows applying edits.'

        $query = @{ name = 'query'; arguments = $Box }
        $found = (Invoke-Mcp $process '潮風' 'tools/call' $query)['result']['structuredContent']
        Assert-Result ($found['revision'] -ceq $Revision -and $found['parts'][0]['id'] -ceq 'paving') 'MCP query did not find paving.'
        $preview = @{ name = 'preview_edits'; arguments = @{ edits = $Edits } }
        $candidate = (Invoke-Mcp $process 3 'tools/call' $preview)['result']['structuredContent']
        $touch = $candidate['world']['touches'] | Where-Object { $_['target'] -ceq 'paving' }
        Assert-Result ($candidate['newRevision'] -ceq $NewRevision -and $touch['offset'][1] -eq 0.5) 'MCP preview disagrees with the CLI proposal.'
        $compare = @{ name = 'compare'; arguments = @{ edits = $Edits; at = @(-6, 1.3, -6) } }
        $comparison = (Invoke-Mcp $process 4 'tools/call' $compare)['result']['structuredContent']
        Assert-Result ($comparison['newRevision'] -ceq $NewRevision -and $comparison['before']['support']['id'] -ceq 'paving' `
            -and $comparison['after']['support']['id'] -ceq 'quayside') 'MCP compare did not reproduce the CLI proposal and probe.'

        $forbidden = Invoke-Mcp $process 5 'tools/call' @{ name = 'apply'; arguments = @{ edits = $Edits } }
        Assert-Result ($forbidden['error']['code'] -eq -32602) 'MCP accepted an unknown mutating tool.'
        $invalid = (Invoke-Mcp $process 6 'tools/call' @{ name = 'probe'; arguments = @{ at = @(0, 1) } })['result']
        Assert-Result ($invalid['isError'] -eq $true -and $invalid['content'][0]['text']) 'MCP lost the invalid argument diagnostic.'

        $legacy = @{ protocolVersion = '2025-11-25'; capabilities = @{}; clientInfo = @{ name = 'smoke'; version = '1' } }
        $initialize = (Invoke-Mcp $process 7 'initialize' $legacy -Legacy)['result']
        Assert-Result ($initialize['protocolVersion'] -ceq '2025-11-25') 'MCP legacy initialization failed.'
        Send-Mcp $process @{ jsonrpc = '2.0'; method = 'notifications/initialized' }
        $inspect = @{ name = 'inspect'; arguments = @{ id = 'paving' } }
        $seen = (Invoke-Mcp $process 8 'tools/call' $inspect -Legacy)['result']
        $legacyPart = Read-Json $seen['content'][0]['text']
        Assert-Result ($legacyPart['revision'] -ceq $Revision -and $legacyPart['part']['at'][1] -eq 1) 'MCP did not retain its base world.'

        $process.StandardInput.Close()
        $extra = $process.StandardOutput.ReadToEndAsync()
        Assert-Result ($process.WaitForExit(10000)) 'MCP did not exit at EOF.'
        $diagnostic = $stderr.GetAwaiter().GetResult()
        Assert-Result ($process.ExitCode -eq 0 -and -not $extra.GetAwaiter().GetResult()) "MCP failed to close cleanly. $diagnostic"
    } finally {
        Close-Ametsuchi $process
    }
}

$tempRoot = [IO.Path]::TrimEndingDirectorySeparator((Get-Item -LiteralPath ([IO.Path]::GetTempPath())).FullName)
$scratchName = "ametsuchi smoke [$([guid]::NewGuid().ToString('N'))] 検証"
$scratch = Join-Path $tempRoot $scratchName
Assert-Result (-not (Test-Path -LiteralPath $scratch)) 'Smoke directory already exists.'
[void][IO.Directory]::CreateDirectory($scratch)
try {
    $world = Join-Path $scratch '港 [base].json'
    $editFile = Join-Path $scratch 'review-edits.json'
    $proposalFile = Join-Path $scratch 'proposal.json'
    $revised = Join-Path $scratch '港 [revised].json'
    $discarded = Join-Path $scratch 'rejected.json'
    $review = Join-Path $scratch 'review.html'
    $comparison = Join-Path $scratch 'comparison.html'

    $marker = '潮風-<!--ametsuchi-smoke-marker'
    $source = Read-Json ([IO.File]::ReadAllText((Join-Path $root 'examples/harbour.json'), $utf8))
    $paving = $source['nodes'] | Where-Object { $_['id'] -ceq 'paving' }
    $paving['tags'] = @($marker)
    Write-Json $world $source
    $sourceBytes = [Convert]::ToBase64String([IO.File]::ReadAllBytes($world))

    $inspection = Read-Json (Invoke-Ametsuchi @('inspect', $world, 'paving'))
    $revision = $inspection['revision']
    Assert-Result ($revision -and $inspection['part']['tags'] -ccontains $marker) 'Inspect lost the Unicode tag or revision.'
    $box = @{ lower = @(-8, 1, -8); upper = @(-4, 1.3, -4); tag = $marker; limit = 1 }
    $query = Read-Json (Invoke-Ametsuchi @('query', $world, '-') -InputText (ConvertTo-Json $box -Compress))
    Assert-Result ($query['total'] -eq 1 -and $query['parts'][0]['id'] -ceq 'paving') 'Query over UTF-8 stdin did not find paving.'
    $probeArgs = @('-6', '1.3', '-6')
    $probe = Read-Json (Invoke-Ametsuchi (@('probe', $world) + $probeArgs))
    Assert-Result ($probe['support']['id'] -ceq 'paving') 'The initial probe did not stand on paving.'
    $sight = Read-Json (Invoke-Ametsuchi @('sight', $world, '-26', '1.11', '-6', '-6', '1.11', '-6'))
    Assert-Result (-not $sight['visible'] -and $sight['blocker']['id'] -ceq 'paving') 'Sight did not hit paving at its original height.'

    Invoke-Ametsuchi @('review', $world, $review) | Out-Null
    $packet = Read-ReviewPacket $review
    $reviewPaving = $packet['parts'] | Where-Object { $_['id'] -ceq 'paving' }
    Assert-Result ($packet['revision'] -ceq $revision -and $reviewPaving['tags'] -ccontains $marker) 'Review changed the revision or tag.'

    # Match the envelope produced by Download edits in the review page.
    $edits = @(@{ op = 'retouch'; target = 'paving'; offset = @(0, 0.5, 0); tint = '#a5c8d4'; hidden = $false })
    Write-Json $editFile @{ revision = $packet['revision']; edits = $edits }
    $proposalText = Invoke-Ametsuchi @('propose', $world, $editFile)
    $proposal = Read-Json $proposalText
    $newRevision = $proposal['newRevision']
    Assert-Result ($proposal['revision'] -ceq $revision -and $newRevision -and $newRevision -cne $revision `
        -and $proposal['delta']['modified'] -ccontains 'paving') 'Propose did not report the paving change.'
    [IO.File]::WriteAllText($proposalFile, $proposalText, $utf8)
    Invoke-Ametsuchi @('apply', $world, $proposalFile, $revised) | Out-Null
    $nextPart = Read-Json (Invoke-Ametsuchi @('inspect', $revised, 'paving'))
    Assert-Result ($nextPart['revision'] -ceq $newRevision -and $nextPart['part']['at'][1] -eq 1.5 `
        -and $nextPart['part']['colour'] -ceq '#a5c8d4') 'Apply did not persist the proposed offset and tint.'
    $nextProbe = Read-Json (Invoke-Ametsuchi (@('probe', $revised) + $probeArgs))
    Assert-Result ($nextProbe['support']['id'] -ceq 'quayside') 'Raising paving did not expose quayside to the probe.'
    $diff = Read-Json (Invoke-Ametsuchi @('diff', $world, $revised))
    Assert-Result ($diff['newRevision'] -ceq $newRevision -and $diff['delta']['counts']['modified'] -eq 1) 'Diff disagrees with the proposal.'
    Invoke-Ametsuchi @('review', $revised, $comparison, $world) | Out-Null
    $paired = Read-ReviewPacket $comparison
    Assert-Result ($paired['revision'] -ceq $newRevision -and $paired['alternative']['revision'] -ceq $revision) 'Review lost one side of the comparison.'

    Invoke-Ametsuchi @('apply', $revised, $editFile, $discarded) -Reject
    Assert-Result (-not (Test-Path -LiteralPath $discarded)) 'A stale edit wrote an output file.'
    $invalidEdit = Join-Path $scratch 'invalid-edits.json'
    $invalidEdits = $edits + @(@{ op = 'retouch'; target = 'missing'; offset = @(0, 0.5, 0) })
    Write-Json $invalidEdit @{ revision = $revision; edits = $invalidEdits }
    Invoke-Ametsuchi @('apply', $world, $invalidEdit, $discarded) -Reject
    Assert-Result (-not (Test-Path -LiteralPath $discarded)) 'An invalid edit sequence wrote a partial world.'
    $revisedBytes = [Convert]::ToBase64String([IO.File]::ReadAllBytes($revised))
    Invoke-Ametsuchi @('apply', $world, $proposalFile, $revised) -Reject
    Assert-Result ($revisedBytes -ceq [Convert]::ToBase64String([IO.File]::ReadAllBytes($revised))) 'Apply overwrote an existing file.'

    $gltfPath = Join-Path $scratch 'harbour.gltf'
    $objPath = Join-Path $scratch 'harbour.obj'
    $planPath = Join-Path $scratch 'harbour.svg'
    Invoke-Ametsuchi @('gltf', $revised, $gltfPath) | Out-Null
    Invoke-Ametsuchi @('obj', $revised, $objPath) | Out-Null
    Invoke-Ametsuchi @('plan', $revised, $planPath) | Out-Null
    $gltf = Read-Json ([IO.File]::ReadAllText($gltfPath, $utf8))
    $buffer = $gltf['buffers'][0]
    $bufferUri = $buffer['uri'] -split ',', 2
    Assert-Result ($gltf['asset']['version'] -ceq '2.0' -and $bufferUri[0] -ceq 'data:application/octet-stream;base64' `
        -and [Convert]::FromBase64String($bufferUri[1]).Length -eq $buffer['byteLength']) 'glTF is missing its embedded geometry.'
    $obj = [IO.File]::ReadAllText($objPath, $utf8)
    Assert-Result ($obj -cmatch '(?m)^v ' -and $obj -cmatch '(?m)^f ') 'OBJ is missing vertices or faces.'
    $plan = [xml][IO.File]::ReadAllText($planPath, $utf8)
    Assert-Result ($plan.DocumentElement.LocalName -ceq 'svg' -and $plan.DocumentElement.ChildNodes.Count -gt 0) 'Plan is missing SVG geometry.'

    $solve = Read-Json (Invoke-Ametsuchi @('solve'))
    Assert-Result ($solve['evaluated'] -eq 104 -and $solve['timingMatches'] -eq 3 -and $solve['jointMatches'] -eq 1) 'Street demo search returned unexpected counts.'
    $baseline = Join-Path $scratch 'baseline.json'
    $witness = Join-Path $scratch 'witness.json'
    Invoke-Ametsuchi @('baseline', $baseline) | Out-Null
    Invoke-Ametsuchi @('witness', '0', $witness) | Out-Null
    $street = Read-Json (Invoke-Ametsuchi @('diff', $baseline, $witness))
    Assert-Result ($street['revision'] -cne $street['newRevision']) 'The street demo did not export a distinct witness world.'
    $trace = Read-Json (Invoke-Ametsuchi @('trace', $baseline, (Join-Path $root 'examples/trace.json')))
    Assert-Result ($trace['windows'].Count -eq 1 -and $trace['windows'][0]['start'] -eq 3.75 `
        -and $trace['windows'][0]['end'] -eq 4.25) 'Trace did not find the expected baseline window.'

    $trail = Read-Json (Invoke-Ametsuchi @('trail', (Join-Path $root 'examples/yard.json'),
        (Join-Path $root 'examples/footsteps.json'), (Join-Path $root 'examples/yard-moved.json')))
    Assert-Result ($trail.steps -eq 9 -and $trail.patches.Count -eq 7 -and
        $trail.patches[2].position[0] -eq 2.25 -and $trail.patches[2].position[2] -eq -0.5 -and
        $trail.patches[5].position[0] -eq -3 -and $trail.patches[5].wear -gt 0.72) 'Trail did not follow its supports.'
    Test-Mcp $world $revision $newRevision $box $edits
    Assert-Result ($sourceBytes -ceq [Convert]::ToBase64String([IO.File]::ReadAllBytes($world))) 'An operation modified the source file.'
} finally {
    $owned = Get-Item -LiteralPath $scratch -Force
    if ($owned.Name -cne $scratchName -or $owned.Parent.FullName -ne $tempRoot `
        -or ($owned.Attributes -band [IO.FileAttributes]::ReparsePoint)) {
        throw 'Refusing to remove a path outside the smoke directory.'
    }
    Remove-Item -LiteralPath $owned.FullName -Recurse -Force
}
Write-Output 'Ametsuchi CLI and MCP smoke tests passed.'
