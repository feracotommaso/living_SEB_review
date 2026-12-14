<#
.SYNOPSIS
  Build the Living SEB app image and, optionally, test it locally or push it to
  the department Harbor registry used by ShinyProxy. The registry address and
  Harbor project are read from registry.local.psd1 (Git-ignored; see
  registry.example.psd1) unless given as arguments.

.EXAMPLE
  .\deploy\shinyproxy\build_push.ps1            # build only
  .\deploy\shinyproxy\build_push.ps1 -Test      # build and run on http://localhost:3838
  .\deploy\shinyproxy\build_push.ps1 -Push      # build and push (VPN on; asks for the Harbor password)
#>
param(
  [string]$Version = "",
  [string]$Registry = "",
  [string]$Project = "",
  [string]$Image = "livingsebapp",
  [switch]$Test,
  [switch]$Push
)

$ErrorActionPreference = "Stop"
$repo = Resolve-Path (Join-Path $PSScriptRoot "..\..")

function Invoke-Docker {
  & docker @args
  if ($LASTEXITCODE -ne 0) { throw "docker $($args -join ' ') failed (exit $LASTEXITCODE)" }
}

# Default tag: the app version declared in app/global.R.
if (-not $Version) {
  $line = Select-String -Path (Join-Path $repo "app\global.R") -Pattern '^app_version <- "(.+)"' | Select-Object -First 1
  if (-not $line) { throw "app_version not found in app/global.R; pass -Version." }
  $Version = $line.Matches[0].Groups[1].Value
}
if ($Push) {
  $settingsFile = Join-Path $PSScriptRoot "registry.local.psd1"
  if (Test-Path $settingsFile) {
    $settings = Import-PowerShellDataFile $settingsFile
    if (-not $Registry) { $Registry = $settings.Registry }
    if (-not $Project) { $Project = $settings.Project }
  }
  if (-not $Registry -or -not $Project -or "$Registry$Project" -match "<") {
    throw "Registry or project missing: copy registry.example.psd1 to registry.local.psd1 and fill it in, or pass -Registry and -Project."
  }
}

$local = "${Image}:$Version"
Write-Host "Building $local and ${Image}:latest from $repo"

Push-Location $repo
try {
  Invoke-Docker build -f deploy/shinyproxy/Dockerfile -t $local -t "${Image}:latest" .
} finally {
  Pop-Location
}

if ($Test) {
  Write-Host "Starting the app on http://localhost:3838 (Ctrl+C to stop)"
  Invoke-Docker run --rm -p 3838:3838 $local
}

if ($Push) {
  $remote = "$Registry/$Project/$Image"
  Write-Host "Logging in to $Registry (Harbor username and password)"
  Invoke-Docker login $Registry
  foreach ($tag in @($Version, "latest")) {
    Invoke-Docker tag $local "${remote}:$tag"
    Invoke-Docker push "${remote}:$tag"
  }
  Write-Host "Pushed ${remote}:$Version and ${remote}:latest"
}
