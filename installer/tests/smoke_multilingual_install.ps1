param(
  [Parameter(Mandatory = $true)][string]$Installer,
  [Parameter(Mandatory = $true)][string]$ScratchDirectory,
  [int]$Port = 4288
)

$ErrorActionPreference = "Stop"
$source = (Resolve-Path -LiteralPath (Join-Path $PSScriptRoot "..\..")).Path
$exe = Get-Item -LiteralPath $Installer
if ($exe.Name -notmatch "_test_only\.exe$") { throw "Supply the non-admin smoke-test installer." }
if (Test-Path -LiteralPath $ScratchDirectory) { throw "Use a new installation test directory." }
$logDir = (New-Item -ItemType Directory -Path $ScratchDirectory).FullName
$app = Join-Path $logDir "Isolated Studio install"
$installLog = Join-Path $logDir "setup.log"
$setup = Start-Process -FilePath $exe.FullName -ArgumentList @(
  "/VERYSILENT", "/SUPPRESSMSGBOXES", "/NORESTART", "/SP-", "/LANG=chinese",
  ('/DIR="' + $app + '"'), ('/LOG="' + $installLog + '"')
) -WindowStyle Hidden -PassThru -Wait
if ($setup.ExitCode -ne 0) { throw "Offline setup exit $($setup.ExitCode); see $installLog" }

$markerFile = Join-Path $app "diagnostics\OFFLINE_PREREQUISITES_COMPLETE.txt"
$passed = Get-Content -LiteralPath $markerFile -Raw
if ($passed -notmatch "preflight=passed") { throw "Offline dependency preflight did not pass." }
Write-Output $passed
$checkedFiles = @("www\studio-app.svg", "assets\JSDMStudio.ico", "www\studio-statistical-choices.json",
                  "www\studio-file-preview-roles.json", "www\studio-benchmark-results.json",
                  "www\studio-benchmark-filters.js", "app.R")
$checkedFiles += @(Get-ChildItem -LiteralPath (Join-Path $source "R") -Filter "*.R" -File | ForEach-Object { "R\" + $_.Name })
foreach ($file in $checkedFiles) {
  $same = (Get-FileHash -LiteralPath (Join-Path $source $file)).Hash -eq
          (Get-FileHash -LiteralPath (Join-Path $app $file)).Hash
  if (-not $same) { throw "Incorrect installed application resource: $file" }
}
Get-ChildItem -LiteralPath (Join-Path $source "www") -Filter "studio-locale-*.json" -File | ForEach-Object {
  $pack = Join-Path $app ("www\" + $_.Name)
  if ((Get-FileHash -LiteralPath $pack).Hash -ne (Get-FileHash -LiteralPath $_.FullName).Hash) {
    throw "Incorrect installed language pack: $pack"
  }
}

$launcher = Start-Process -FilePath (Join-Path $app "JSDMStudioLauncher.exe") -ArgumentList "--runtime-check" -WindowStyle Hidden -Wait -PassThru
if ($launcher.ExitCode -ne 0) { throw "The packaged native launcher failed its runtime check." }

$env:JSDM_STUDIO_PREFERENCES_FILE = Join-Path $logDir "prefs.json"
foreach ($name in @("LC_ALL", "LC_COLLATE", "LC_CTYPE", "LC_MONETARY", "LC_TIME", "LANG", "LANGUAGE")) {
  [Environment]::SetEnvironmentVariable($name, $null, "Process")
}
$r = Join-Path $app "runtimes\R-4.5.3\bin\x64\Rscript.exe"
$http = "http://127.0.0.1:$Port"
$launchArgs = @{
  FilePath = $r
  ArgumentList = @("run_shiny_backend.R", "$Port", "--browser", "--no-open")
  WindowStyle = "Hidden"
  WorkingDirectory = $app
  PassThru = $true
  RedirectStandardOutput = Join-Path $logDir "backend.out"
  RedirectStandardError = Join-Path $logDir "backend.err"
}
$backend = Start-Process @launchArgs
try {
  $deadline = [DateTime]::UtcNow.AddSeconds(90)
  do {
    if ($backend.HasExited) { throw "Installed backend exited; see $logDir\backend.err" }
    $ready = $false
    try { $ready = (Invoke-WebRequest -Uri $http -TimeoutSec 2 -UseBasicParsing).StatusCode -eq 200 } catch {}
    if (-not $ready) { Start-Sleep -Milliseconds 500 }
  } until ($ready -or [DateTime]::UtcNow -ge $deadline)
  if (-not $ready) { throw "Installed backend did not become ready." }
  node (Join-Path $source "tests\localization_smoke.cjs") $http (Join-Path $logDir "screenshots")
  if ($LASTEXITCODE -ne 0) { throw "Installed UI failed localization smoke test." }
  node (Join-Path $source "tests\localization_workflows_audit.cjs") $http (Join-Path $logDir "screenshots")
  if ($LASTEXITCODE -ne 0) { throw "Installed UI failed the all-workflows localization audit." }
  node (Join-Path $source "tests\localization_terminology.cjs") $http (Join-Path $logDir "terminology-zh.png")
  if ($LASTEXITCODE -ne 0) { throw "Installed UI failed the scientific terminology audit." }
} finally {
  if (-not $backend.HasExited) { Stop-Process -Id $backend.Id -ErrorAction SilentlyContinue }
}
Write-Output "WINDOWS_OFFLINE_INSTALL_AND_LOCALIZATION_OK"
