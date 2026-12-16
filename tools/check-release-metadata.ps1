[CmdletBinding()]
param(
    [Parameter(Mandatory = $true)]
    [string]$ExpectedVersion
)

Set-StrictMode -Version Latest
$ErrorActionPreference = 'Stop'

$RepoRoot = [System.IO.Path]::GetFullPath(
    (Join-Path (Split-Path -Parent $MyInvocation.MyCommand.Path) '..'))
$DocsRoot = Join-Path $RepoRoot 'docs'
$Issues = [System.Collections.Generic.List[string]]::new()

function Add-Issue {
    param([string]$Message)
    $Issues.Add($Message)
}

function Test-Match {
    param(
        [string]$File,
        [string]$What,
        [string]$Pattern
    )
    $Text = Get-Content -LiteralPath $File -Raw
    $IsMatch = [regex]::IsMatch(
        $Text, $Pattern, [System.Text.RegularExpressions.RegexOptions]::Multiline)
    if (-not $IsMatch) {
        Add-Issue "$File : $What"
    }
}

$Readme = Join-Path $RepoRoot 'README.md'
$ReadmeText = Get-Content -LiteralPath $Readme -Raw
if ($ExpectedVersion -notmatch '^\d+\.\d+\.\d+(?:-rc\.\d+)?$') {
    throw "Expected a release or release candidate version."
}
$NumericVersion = $ExpectedVersion -replace '-rc\.\d+$', ''
$IsCandidate = $ExpectedVersion -ne $NumericVersion
$BadgeVersion = $ExpectedVersion.Replace('-', '--')
$BadgePattern = 'badge/version-' + [regex]::Escape($BadgeVersion) + '-[A-Za-z0-9]+\.svg'
if ($ReadmeText -cnotmatch $BadgePattern -or -not $ReadmeText.Contains('alt="Version ' + $ExpectedVersion + '"')) {
    Add-Issue 'README.md : version badge does not match the expected version'
}

$PackageFile = Join-Path $RepoRoot 'package/lazarus/ThreadSafeCollections.lpk'
[xml]$Package = Get-Content -LiteralPath $PackageFile -Raw
$VersionNode = $Package.SelectSingleNode('/CONFIG/Package/Version')
$Major = $VersionNode.GetAttribute('Major')
if ($Major -eq '') { $Major = '0' }
$PackageVersion = "$Major.$($VersionNode.GetAttribute('Minor')).$($VersionNode.GetAttribute('Release'))"
$VersionPattern = [regex]::Escape($ExpectedVersion) + '(?![\w-]|\.\d)'
if ($Package.CONFIG.Package.Description.Value -cnotmatch ("ThreadSafeCollections-FP v" + $VersionPattern)) {
    Add-Issue 'Lazarus package description is missing the release label'
}
if ($PackageVersion -ne $NumericVersion) {
    Add-Issue "$PackageFile : package version '$PackageVersion' does not match '$NumericVersion'"
}

$DocsHome = Join-Path $DocsRoot 'start/index.md'
$Catalog = Get-Content -LiteralPath (Join-Path $DocsRoot 'versions.json') -Raw | ConvertFrom-Json
$Layout = Get-Content -LiteralPath (Join-Path $DocsRoot 'layout.json') -Raw | ConvertFrom-Json
$CurrentEntries = @($Catalog.versions | Where-Object { $_.release -eq $ExpectedVersion })
$CheckoutVersion = $Catalog.current
if ($Catalog.PSObject.Properties['candidate']) {
    $CheckoutVersion = $Catalog.candidate
    if (-not $IsCandidate) { Add-Issue 'Remove candidate when promoting a stable release' }
}
if ($Catalog.current -notmatch '^\d+\.\d+\.\d+$' -or $Catalog.current -notin $Catalog.versions.release) {
    Add-Issue 'The default manual must be a listed stable release'
}
if ($CheckoutVersion -ne $ExpectedVersion -or $Layout.release -ne $ExpectedVersion) {
    Add-Issue 'docs/versions.json and docs/layout.json must identify the expected release'
}
if ($CurrentEntries.Count -ne 1 -or $CurrentEntries[0].source_ref -cne "v$ExpectedVersion") {
    Add-Issue "docs/versions.json must map $ExpectedVersion to tag v$ExpectedVersion exactly once"
}
Test-Match $DocsHome "documentation home does not mention version $ExpectedVersion" `
    ('ThreadSafeCollections-FP ' + $VersionPattern)
Test-Match $DocsHome "documentation home does not link RELEASE-NOTES-v$ExpectedVersion.md" `
    ('RELEASE-NOTES-v' + [regex]::Escape($ExpectedVersion) + '\.md')
Test-Match $DocsHome "documentation home does not link PR_v$ExpectedVersion.md" `
    ('PR_v' + [regex]::Escape($ExpectedVersion) + '\.md')

$Changelog = Join-Path $RepoRoot 'CHANGELOG.md'
Test-Match $Changelog "CHANGELOG.md has no '$ExpectedVersion' entry" `
    ('^\s*## \[' + [regex]::Escape($ExpectedVersion) + '\]')

$ReleaseNotes = Join-Path $DocsRoot "history/RELEASE-NOTES-v$ExpectedVersion.md"
if (-not (Test-Path -LiteralPath $ReleaseNotes)) {
    Add-Issue "missing $ReleaseNotes"
}
else {
    Test-Match $ReleaseNotes 'release notes title does not mention the expected version' `
        ('^# ThreadSafeCollections-FP v' + $VersionPattern)
}

$CheatSheet = Join-Path $DocsRoot 'start/cheat-sheet.md'
Test-Match $CheatSheet 'generated cheat sheet does not report the expected package version' `
    ('Package version: `' + [regex]::Escape($NumericVersion) + '`')
if ($IsCandidate) {
    Test-Match $CheatSheet 'missing release candidate label' ([regex]::Escape($ExpectedVersion))
}

if (-not $IsCandidate -and (Get-Content -LiteralPath $CheatSheet -Raw) -match '(?m)^Release candidate ') {
    Add-Issue 'Remove the release candidate label from the stable cheat sheet'
}

if ($Issues.Count -gt 0) {
    Write-Host "Release metadata checks for v$ExpectedVersion found problems:"
    foreach ($Issue in $Issues) {
        Write-Host "  - $Issue"
    }
    exit 1
}

Write-Host "Release metadata checks for v$ExpectedVersion passed."
