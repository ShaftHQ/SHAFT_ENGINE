param(
    [string] $Client,
    [string] $Version = $(if ([string]::IsNullOrWhiteSpace($env:SHAFT_MCP_VERSION)) { "" } else { $env:SHAFT_MCP_VERSION.Trim() }),
    [Parameter(ValueFromRemainingArguments = $true)]
    [string[]] $RemainingArguments = @()
)

function Install-ShaftMcp {
    [CmdletBinding()]
    param(
        [string] $Client,
        [string] $Version = $(if ([string]::IsNullOrWhiteSpace($env:SHAFT_MCP_VERSION)) { "" } else { $env:SHAFT_MCP_VERSION.Trim() }),
        [string[]] $Arguments = @()
    )

    Set-StrictMode -Version Latest
    $ErrorActionPreference = "Stop"
    $ProgressPreference = "SilentlyContinue"

    try {
        [Net.ServicePointManager]::SecurityProtocol = [Net.ServicePointManager]::SecurityProtocol -bor [Net.SecurityProtocolType]::Tls12
    } catch {
    }

    $hasPrevOutputEncoding = $false
    $prevOutputEncoding = $null
    try {
        $prevOutputEncoding = [Console]::OutputEncoding
        $hasPrevOutputEncoding = $true
        [Console]::OutputEncoding = [System.Text.UTF8Encoding]::new($false)
    } catch {
    }
    $prevPythonUtf8 = $env:PYTHONUTF8
    $prevPythonIoEncoding = $env:PYTHONIOENCODING
    $prevPsModulePath = $env:PSModulePath
    $exitCode = 0
    try {
        $env:PYTHONUTF8 = "1"
        $env:PYTHONIOENCODING = "utf-8"

    if ($PSVersionTable.PSVersion.Major -lt 6 -and -not [string]::IsNullOrWhiteSpace($PSHOME)) {
        $psModules = Join-Path $PSHOME "Modules"
        $segments = @(
            ($env:PSModulePath -split ";") | Where-Object {
                -not [string]::IsNullOrWhiteSpace($_) -and ($_ -notmatch '(?i)[\\/]PowerShell[\\/][67](?:\.\d+)?(?:[\\/]|$)')
            }
        )
        if ($segments -notcontains $psModules) {
            $segments = @($psModules) + $segments
        }
        $env:PSModulePath = ($segments -join ";")
    }

    $pythonRelease = "20260610"
    $pythonVersion = "3.13.14"
    $pythonAssets = @{
        "x86_64-pc-windows-msvc" = @{
            Url = "https://github.com/astral-sh/python-build-standalone/releases/download/20260610/cpython-3.13.14%2B20260610-x86_64-pc-windows-msvc-install_only.tar.gz"
            Sha256 = "9a77f87ec431f16e79fc7e90d9115edf187d18b64100b6f6c27189f419fd79be"
        }
        "aarch64-pc-windows-msvc" = @{
            Url = "https://github.com/astral-sh/python-build-standalone/releases/download/20260610/cpython-3.13.14%2B20260610-aarch64-pc-windows-msvc-install_only.tar.gz"
            Sha256 = "7146b88d4b8fcd2f7154f516dee051b0891536bf48a1c2fe625a540c7bc06be6"
        }
    }

    function Fail([string] $Message, [int] $Code = 1) {
        [Console]::Error.WriteLine("install-shaft-agentic-tools: $Message")
        exit $Code
    }

    function Show-Banner {
        [Console]::Error.WriteLine("SHAFT Engine Agentic Tools Bootstrap")
    }

    function Get-BootstrapRoot {
        if (-not [string]::IsNullOrWhiteSpace($env:SHAFT_MCP_BOOTSTRAP_HOME)) {
            return [System.IO.Path]::GetFullPath($env:SHAFT_MCP_BOOTSTRAP_HOME)
        }
        $base = $env:LOCALAPPDATA
        if ([string]::IsNullOrWhiteSpace($base)) {
            $base = Join-Path $HOME "AppData\Local"
        }
        return (Join-Path $base "ShaftHQ\shaft-mcp\bootstrap")
    }

    function Get-FileSha256([string] $Path) {
        $stream = [System.IO.File]::OpenRead($Path)
        try {
            $sha256 = [System.Security.Cryptography.SHA256]::Create()
            try {
                $hash = $sha256.ComputeHash($stream)
                return -join ($hash | ForEach-Object { $_.ToString("x2") })
            } finally {
                $sha256.Dispose()
            }
        } finally {
            $stream.Dispose()
        }
    }

    function Save-Url([string] $Url, [string] $OutFile) {
        New-Item -ItemType Directory -Force -Path (Split-Path -Parent $OutFile) | Out-Null
        $lastError = $null
        for ($attempt = 1; $attempt -le 3; $attempt++) {
            try {
                $curl = Get-Command "curl.exe" -ErrorAction SilentlyContinue
                if ($null -ne $curl) {
                    & $curl.Source -fL --retry 3 --progress-bar -o $OutFile $Url
                    if ($LASTEXITCODE -eq 0) {
                        return
                    }
                    throw "curl.exe exited with code $LASTEXITCODE"
                }
                Invoke-WebRequest -UseBasicParsing -Uri $Url -OutFile $OutFile
                return
            } catch {
                $lastError = $_.Exception
                Start-Sleep -Seconds $attempt
            }
        }
        throw $lastError
    }

    function Test-WindowsAppsStub([string] $Path) {
        if ([string]::IsNullOrWhiteSpace($Path)) {
            return $true
        }
        if ($Path -match '(?i)[\\/]WindowsApps[\\/]') {
            return $true
        }
        try {
            $item = Get-Item -LiteralPath $Path -ErrorAction SilentlyContinue
            if ($null -ne $item -and (-not $item.PSIsContainer) -and $item.Length -eq 0) {
                return $true
            }
        } catch {
            return $false
        }
        return $false
    }

    function Test-PythonCommand([string] $Executable, [string[]] $Prefix = @()) {
        if (Test-WindowsAppsStub $Executable) {
            return $false
        }
        try {
            & $Executable @Prefix -c "import sys; raise SystemExit(0 if sys.version_info >= (3, 9) else 1)" 2>$null | Out-Null
            return ($LASTEXITCODE -eq 0 -and $LASTEXITCODE -ne 9009)
        } catch {
            return $false
        }
    }

    function Find-Python {
        # Probe `py -3` BEFORE `python3`/`python` so Microsoft Store 0-byte WindowsApps
        # app-execution-alias stubs (exit 9009) never hijack or pop open the Store.
        foreach ($launcher in @(Get-Command "py" -All -ErrorAction SilentlyContinue)) {
            if ($null -ne $launcher -and -not [string]::IsNullOrWhiteSpace($launcher.Source) -and (Test-PythonCommand $launcher.Source @("-3"))) {
                return [pscustomobject] @{ Command = $launcher.Source; Prefix = @("-3") }
            }
        }
        foreach ($name in @("python3", "python")) {
            foreach ($command in @(Get-Command $name -All -ErrorAction SilentlyContinue)) {
                if ($null -ne $command -and -not [string]::IsNullOrWhiteSpace($command.Source) -and (Test-PythonCommand $command.Source)) {
                    return [pscustomobject] @{ Command = $command.Source; Prefix = @() }
                }
            }
        }
        return $null
    }

    function Get-PythonTarget {
        switch (([System.Runtime.InteropServices.RuntimeInformation]::ProcessArchitecture).ToString()) {
            "X64" { return "x86_64-pc-windows-msvc" }
            "Arm64" { return "aarch64-pc-windows-msvc" }
            default { Fail "Unsupported Windows architecture: $([System.Runtime.InteropServices.RuntimeInformation]::ProcessArchitecture)" 3 }
        }
    }

    function Find-PortablePython([string] $InstallRoot) {
        foreach ($name in @("python.exe", "python3.exe")) {
            foreach ($candidate in Get-ChildItem -LiteralPath $InstallRoot -Filter $name -Recurse -ErrorAction SilentlyContinue) {
                if (Test-PythonCommand $candidate.FullName) {
                    return $candidate.FullName
                }
            }
        }
        return $null
    }

    function Install-PortablePython([string] $Root) {
        $target = Get-PythonTarget
        $asset = $pythonAssets[$target]
        $installRoot = Join-Path $Root "tools\python\$pythonVersion-$pythonRelease-$target"
        $cached = if (Test-Path -LiteralPath $installRoot) { Find-PortablePython $installRoot } else { $null }
        if ($null -ne $cached) {
            return [pscustomobject] @{ Command = $cached; Prefix = @() }
        }

        $tar = Get-Command "tar" -ErrorAction SilentlyContinue
        if ($null -eq $tar) {
            Fail "Python is unavailable and tar is required to extract the portable Python runtime." 3
        }

        $download = Join-Path $Root "downloads\python-$pythonVersion-$pythonRelease-$target.tar.gz"
        Write-Host "Downloading portable Python $pythonVersion for $target..."
        Save-Url $asset.Url $download
        $actual = Get-FileSha256 $download
        if ($actual -ne $asset.Sha256) {
            Fail "Checksum verification failed for the portable Python runtime." 3
        }

        $temporary = Join-Path $Root "tools\python\.extract-$PID"
        Remove-Item -LiteralPath $temporary -Recurse -Force -ErrorAction SilentlyContinue
        Remove-Item -LiteralPath $installRoot -Recurse -Force -ErrorAction SilentlyContinue
        New-Item -ItemType Directory -Force -Path $temporary | Out-Null
        & $tar.Source -xzf $download -C $temporary
        if ($LASTEXITCODE -ne 0) {
            Fail "Could not extract the portable Python runtime." 3
        }
        New-Item -ItemType Directory -Force -Path (Split-Path -Parent $installRoot) | Out-Null
        Move-Item -LiteralPath $temporary -Destination $installRoot -Force
        $python = Find-PortablePython $installRoot
        if ($null -eq $python) {
            Fail "Portable Python archive did not contain a usable Python executable." 3
        }
        return [pscustomobject] @{ Command = $python; Prefix = @() }
    }

    function Test-ShaftEngineRepoCheckout([string] $ScriptDirectory) {
        if ([string]::IsNullOrWhiteSpace($ScriptDirectory)) {
            return $false
        }
        $repoPom = Join-Path $ScriptDirectory "..\..\pom.xml"
        if (-not (Test-Path -LiteralPath $repoPom)) {
            return $false
        }
        try {
            return (Get-Content -LiteralPath $repoPom -Raw) -match "<artifactId>\s*shaft-parent\s*</artifactId>"
        } catch {
            return $false
        }
    }

    function Resolve-LatestReleaseTag([string] $Repository) {
        $response = Invoke-WebRequest -UseBasicParsing -Uri "https://github.com/$Repository/releases/latest" -Method Head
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
        Fail "Unable to resolve latest release tag from $finalUri" 3
    }

    function Test-ReleaseAssetChecksum([string] $SumsPath, [string] $TargetPath, [string] $AssetName) {
        $expected = $null
        foreach ($line in (Get-Content -LiteralPath $SumsPath)) {
            if ($line -match "^([0-9a-fA-F]{64})\s+\*?(.+)$" -and $Matches[2].Trim() -eq $AssetName) {
                $expected = $Matches[1].ToLowerInvariant()
                break
            }
        }
        if (-not $expected) {
            Fail "Missing checksum entry for $AssetName in SHA256SUMS." 3
        }
        $actual = Get-FileSha256 $TargetPath
        if ($actual -ne $expected) {
            Fail "Checksum verification failed for $AssetName." 3
        }
    }

    function Resolve-PythonInstallerScript([string] $Root) {
        if ((-not [string]::IsNullOrWhiteSpace($PSScriptRoot)) -and (Test-ShaftEngineRepoCheckout $PSScriptRoot)) {
            $local = Join-Path $PSScriptRoot "install_shaft_agentic_tools.py"
            if (Test-Path -LiteralPath $local) {
                return (Resolve-Path -LiteralPath $local).Path
            }
        }
        $target = Join-Path $Root "scripts\install_shaft_agentic_tools.py"
        if (-not [string]::IsNullOrWhiteSpace($env:SHAFT_MCP_INSTALLER_PYTHON_URL)) {
            Save-Url $env:SHAFT_MCP_INSTALLER_PYTHON_URL $target
            return $target
        }
        $repository = if ([string]::IsNullOrWhiteSpace($env:SHAFT_MCP_REPOSITORY)) { "AutomatestHQ/shaft" } else { $env:SHAFT_MCP_REPOSITORY }
        $ref = $env:SHAFT_MCP_INSTALLER_REF
        $baseOverride = $env:SHAFT_MCP_INSTALLER_BASE_URL
        if ((-not [string]::IsNullOrWhiteSpace($ref)) -and [string]::IsNullOrWhiteSpace($baseOverride)) {
            $url = "https://raw.githubusercontent.com/$repository/$ref/scripts/mcp/install_shaft_agentic_tools.py"
            Save-Url $url $target
            return $target
        }
        $defaultReleaseTag = ""
        $tag = if ([string]::IsNullOrWhiteSpace($env:SHAFT_MCP_RELEASE_TAG)) { $defaultReleaseTag } else { $env:SHAFT_MCP_RELEASE_TAG }
        if ([string]::IsNullOrWhiteSpace($baseOverride) -and [string]::IsNullOrWhiteSpace($tag)) {
            $tag = Resolve-LatestReleaseTag $repository
        }
        if (-not [string]::IsNullOrWhiteSpace($tag)) {
            $env:SHAFT_MCP_RELEASE_TAG = $tag
        }
        $baseUrl = if ([string]::IsNullOrWhiteSpace($baseOverride)) {
            "https://github.com/$repository/releases/download/$tag"
        } else {
            $baseOverride.TrimEnd("/")
        }
        $sums = Join-Path $Root "scripts\SHA256SUMS"
        Save-Url "$baseUrl/SHA256SUMS" $sums
        Save-Url "$baseUrl/install_shaft_agentic_tools.py" $target
        Test-ReleaseAssetChecksum $sums $target "install_shaft_agentic_tools.py"
        return $target
    }

    $root = Get-BootstrapRoot
    New-Item -ItemType Directory -Force -Path $root | Out-Null
    $python = Find-Python
    if ($null -eq $python) {
        $uvCmd = Get-Command "uv" -ErrorAction SilentlyContinue
        if ($null -ne $uvCmd) {
            try {
                & $uvCmd.Source python install 3.14 --no-progress 2>$null | Out-Null
                $uvPy = (& $uvCmd.Source python find 3.14 2>$null | Select-Object -First 1)
                if (-not [string]::IsNullOrWhiteSpace($uvPy) -and (Test-PythonCommand $uvPy)) {
                    $python = [pscustomobject] @{ Command = $uvPy; Prefix = @() }
                }
            } catch {
                $python = $null
            }
        }
    }
    if ($null -eq $python) {
        $python = Install-PortablePython $root
    }
    $installer = Resolve-PythonInstallerScript $root

    $installerArguments = @($installer)
    if (-not [string]::IsNullOrWhiteSpace($Client)) {
        $installerArguments += @("--client", $Client)
    }
    $trimmedVersion = if ([string]::IsNullOrWhiteSpace($Version)) { "" } else { $Version.Trim() }
    if (-not [string]::IsNullOrWhiteSpace($trimmedVersion)) {
        $installerArguments += @("--version", $trimmedVersion)
    }
    if ($null -ne $Arguments -and $Arguments.Count -gt 0) {
        $installerArguments += $Arguments
    }

    $pythonArguments = @()
    if ($null -ne $python.Prefix -and $python.Prefix.Count -gt 0) {
        $pythonArguments += $python.Prefix
    }
    $pythonArguments += $installerArguments
    & $python.Command @pythonArguments
    $exitCode = $LASTEXITCODE
    } finally {
        if ($hasPrevOutputEncoding -and $null -ne $prevOutputEncoding) {
            try { [Console]::OutputEncoding = $prevOutputEncoding } catch {}
        }
        if ($null -eq $prevPythonUtf8) {
            Remove-Item Env:\PYTHONUTF8 -ErrorAction SilentlyContinue
        } else {
            $env:PYTHONUTF8 = $prevPythonUtf8
        }
        if ($null -eq $prevPythonIoEncoding) {
            Remove-Item Env:\PYTHONIOENCODING -ErrorAction SilentlyContinue
        } else {
            $env:PYTHONIOENCODING = $prevPythonIoEncoding
        }
        if ($null -eq $prevPsModulePath) {
            Remove-Item Env:\PSModulePath -ErrorAction SilentlyContinue
        } else {
            $env:PSModulePath = $prevPsModulePath
        }
    }
    exit $exitCode
}

if ($PSCommandPath) {
    Install-ShaftMcp -Client $Client -Version $Version -Arguments $RemainingArguments
}
