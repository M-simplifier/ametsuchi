#requires -Version 7.0
[CmdletBinding()]
param(
    [Parameter(Mandatory)][string]$Exe,
    [Parameter(Mandatory)][string]$Destination
)

Set-StrictMode -Version Latest
$ErrorActionPreference = 'Stop'
$PSNativeCommandUseErrorActionPreference = $false
$renderer = (Get-Item -LiteralPath $Exe -ErrorAction Stop).FullName
$world = Join-Path $PSScriptRoot 'examples/canal-court.json'
if (Test-Path -LiteralPath $Destination) { throw 'Choose a new directory for these four captures.' }
$folder = (New-Item -ItemType Directory -Path $Destination).FullName
$hashes = @{}
foreach ($mode in 'default', 'broad', 'tight', 'off') {
    $path = Join-Path $folder "$mode.png"
    $options = @('still', $world, $path, '--size', '800x450', '--eye', '8', '10', '32', '--target', '0', '3', '-6')
    if ($mode -ne 'default') { $options += @('--contact', $mode) }
    & $renderer @options
    if ($LASTEXITCODE -ne 0) { throw "Failed to render $mode" }
    $hashes[$mode] = (Get-FileHash -LiteralPath $path -Algorithm SHA256).Hash
}
if ($hashes.default -ne $hashes.broad) { throw 'The default has changed.' }
if (($hashes.Values | Sort-Object -Unique).Count -ne 3) { throw 'Expected three distinct contact treatments.' }
$invalid = Join-Path $folder 'invalid.png'
$reason = & $renderer still $world $invalid --contact unknown 2>&1 | Out-String
if ($LASTEXITCODE -eq 0 -or (Test-Path -LiteralPath $invalid) -or $reason -notmatch '--contact tight') {
    throw 'The viewer must reject unknown contact modes before drawing.'
}
Write-Output "Default matches broad. Tight and off produce distinct captures. Inspect the four stills in $folder."
