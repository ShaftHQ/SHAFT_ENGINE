# Install SHAFT Agentic Tools (MCP, CLI, and skills) into the current directory.
# Change into the target project first:
#   irm "https://github.com/ShaftHQ/SHAFT_ENGINE/releases/latest/download/install.ps1" | iex
# Set $env:SHAFT_MCP_INSTALLER_REF = "main" to test unreleased installer scripts from main.
[CmdletBinding()]
param()

Set-StrictMode -Version Latest
$ErrorActionPreference = "Stop"

$defaultReleaseTag = ""

function Resolve-LatestReleaseTag([string] $Repo) {
    $response = Invoke-WebRequest -UseBasicParsing -Uri "https://github.com/$Repo/releases/latest" -Method Head
    $base = $response.BaseResponse
    if ($base.PSObject.Properties['ResponseUri'] -and $base.ResponseUri) {
        $finalUri = [string]$base.ResponseUri
    } elseif ($base.PSObject.Properties['RequestMessage'] -and $base.RequestMessage -and $base.RequestMessage.RequestUri) {
        $finalUri = [string]$base.RequestMessage.RequestUri
    } else {
        $finalUri = ""
    }
    if ($finalUri -match "/releases/tag/([^/?#]+)") {
        return $Matches[1]
    }
    throw "Unable to resolve latest release tag from $finalUri"
}

function Verify-ReleaseChecksum([string] $SumsPath, [string] $TargetPath, [string] $AssetName) {
    $expected = $null
    foreach ($line in (Get-Content -LiteralPath $SumsPath)) {
        if ($line -match "^([0-9a-fA-F]{64})\s+\*?(.+)$" -and $Matches[2].Trim() -eq $AssetName) {
            $expected = $Matches[1].ToLowerInvariant()
            break
        }
    }
    if (-not $expected) {
        throw "Missing checksum entry for $AssetName in SHA256SUMS."
    }
    $actual = (Get-FileHash -LiteralPath $TargetPath -Algorithm SHA256).Hash.ToLowerInvariant()
    if ($actual -ne $expected) {
        throw "Checksum verification failed for $AssetName (expected $expected, got $actual)."
    }
}

$repository = [string]$env:SHAFT_MCP_REPOSITORY
if ([string]::IsNullOrWhiteSpace($repository)) {
    $repository = "ShaftHQ/SHAFT_ENGINE"
}
$branch = [string]$env:SHAFT_MCP_INSTALLER_REF
$baseOverride = [string]$env:SHAFT_MCP_INSTALLER_BASE_URL
$work = Join-Path ([System.IO.Path]::GetTempPath()) ("shaft-agentic-tools-one-liner-" + [guid]::NewGuid().ToString("N"))
New-Item -ItemType Directory -Path $work | Out-Null
try {
    $script = Join-Path $work "install-shaft-agentic-tools.ps1"
    if ((-not [string]::IsNullOrWhiteSpace($baseOverride)) -or [string]::IsNullOrWhiteSpace($branch)) {
        $tag = [string]$env:SHAFT_MCP_RELEASE_TAG
        if ([string]::IsNullOrWhiteSpace($tag)) {
            $tag = $defaultReleaseTag
        }
        if ([string]::IsNullOrWhiteSpace($baseOverride) -and [string]::IsNullOrWhiteSpace($tag)) {
            $tag = Resolve-LatestReleaseTag $repository
        }
        $baseUrl = if ([string]::IsNullOrWhiteSpace($baseOverride)) {
            "https://github.com/$repository/releases/download/$tag"
        } else {
            $baseOverride.TrimEnd("/")
        }
        if (-not [string]::IsNullOrWhiteSpace($tag)) {
            $env:SHAFT_MCP_RELEASE_TAG = $tag
        }
        $label = if ([string]::IsNullOrWhiteSpace($tag)) { "release" } else { $tag }
        Write-Output "Installing SHAFT Agentic Tools into $((Get-Location).Path) from $repository@$label"
        $sums = Join-Path $work "SHA256SUMS"
        Invoke-WebRequest -UseBasicParsing -Uri "$baseUrl/SHA256SUMS" -OutFile $sums
        Invoke-WebRequest -UseBasicParsing -Uri "$baseUrl/install-shaft-agentic-tools.ps1" -OutFile $script
        Verify-ReleaseChecksum $sums $script "install-shaft-agentic-tools.ps1"
    }
    else {
        $url = "https://raw.githubusercontent.com/$repository/$branch/scripts/mcp/install-shaft-agentic-tools.ps1"
        Write-Output "Installing SHAFT Agentic Tools into $((Get-Location).Path) from $repository@$branch"
        Invoke-WebRequest -UseBasicParsing -Uri $url -OutFile $script
    }
    & $script
    if ($LASTEXITCODE -ne 0) {
        throw "SHAFT Agentic Tools installer failed with exit $LASTEXITCODE"
    }
}
finally {
    Remove-Item -LiteralPath $work -Recurse -Force -ErrorAction SilentlyContinue
}
