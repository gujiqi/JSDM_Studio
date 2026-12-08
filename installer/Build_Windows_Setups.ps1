param(
  [Parameter(Mandatory = $true)][string]$StageRoot,
  [Parameter(Mandatory = $true)][string]$DependencyKitRoot,
  [Parameter(Mandatory = $true)][string]$ReleaseDirectory,
  [string]$Compiler = "${env:ProgramFiles(x86)}\Inno Setup 6\ISCC.exe",
  [switch]$SmokeTest
)

$ErrorActionPreference = "Stop"
$source = (Resolve-Path -LiteralPath (Join-Path $PSScriptRoot "..")).Path
$stage = (Resolve-Path -LiteralPath $StageRoot).Path
$kit = (Resolve-Path -LiteralPath $DependencyKitRoot).Path
if ($stage -eq $source) { throw "Supply a separate, audited app stage, not the working tree." }
$versionLine = Select-String -LiteralPath (Join-Path $source "app.R") -Pattern '^studio_version <- "([0-9.]+)"'
if (-not $versionLine) { throw "Could not read Studio version." }
$version = $versionLine.Matches[0].Groups[1].Value
$launcher = Join-Path $stage "JSDMStudioLauncher.exe"
if ((Get-Item -LiteralPath $launcher).VersionInfo.ProductVersion -ne $version) {
  throw "Publish the self-contained win-x64 launcher matching Studio $version into the stage first."
}
$probe = Start-Process -FilePath $launcher -ArgumentList "--runtime-check" -WindowStyle Hidden -Wait -PassThru
if ($probe.ExitCode -ne 0) { throw "The staged launcher failed its .NET runtime check." }
foreach ($required in @(
  "external_packages\hmsc-hpc-main\setup.py",
  "workflow_scripts\hmschpc_runner.py",
  "workflow_scripts\universal_benchmark_runner.R",
  "workflow_scripts\public_maximum_upload_case_suite.R", "workflow_scripts\public_trait_phylogeny_model_audit.R",
  "R\hmschpc_adapter.R", "R\boral_adapter.R", "R\gjam_adapter.R", "R\jsdm_adapter.R", "R\spoccupancy_adapter.R",
  "config.yml"
)) {
  if (-not (Test-Path -LiteralPath (Join-Path $stage $required) -PathType Leaf)) {
    throw "Incomplete application stage: $required"
  }
}
foreach ($required in @(
  "windows_r\R-4.5.3\bin\x64\Rscript.exe",
  "windows_jags\JAGS-4.3.2\x64\bin\libjags-4.dll",
  "windows_python\python-3.10.11-amd64\python.exe",
  "r_packages\bin\windows\contrib\4.5\PACKAGES",
  "python_wheels\hmschpc_cpu\requirements-hmschpc-cpu.txt",
  "python_wheels\sjsdm_cpu\requirements-sjsdm-cpu.txt"
)) {
  if (-not (Test-Path -LiteralPath (Join-Path $kit $required) -PathType Leaf)) {
    throw "Incomplete offline kit: $required"
  }
}

$updates = @(
  "app.R", "run_shiny_backend.R", "Launch_JSDMStudio.bat", "Launch_in_default_browser.bat",
  "docs\WORKBENCH_0_4.md",
  "workflow_scripts\universal_benchmark_runner.R",
  "docs\LOCALIZATION.md",
  "assets\JSDMStudio.ico", "assets\JSDMStudio_logo.png",
  "README.md", "User_Installation_Guide_Required.md", "docs\RELEASE_INSTALLATION.md",
  "docs\WINDOWS_FULL_OFFLINE_INSTALL.md", "docs\WINDOWS_RUNTIME_PROVENANCE.md",
  "installer\platforms\INSTALL_MACOS.md", "installer\platforms\INSTALL_LINUX.md",
  "installer\JSDMStudio_Setup.iss", "installer\JSDMStudio_Full_Offline_Setup.iss",
  "webview2_launcher\Program.cs", "webview2_launcher\JSDMStudioLauncher.csproj", "webview2_launcher\app.manifest"
)
foreach ($relative in $updates) {
  Copy-Item -LiteralPath (Join-Path $source $relative) -Destination (Join-Path $stage $relative) -Force
}
Get-ChildItem -LiteralPath (Join-Path $source "R") -Filter "*.R" -File |
  Copy-Item -Destination (Join-Path $stage "R") -Force
$langStage = New-Item -ItemType Directory -Path (Join-Path $stage "installer\localization\inno") -Force
Copy-Item -LiteralPath (Join-Path $source "installer\localization\setup-generated.iss") -Destination $langStage.Parent.FullName -Force
Get-ChildItem -LiteralPath (Join-Path $source "installer\localization\inno") -File -Filter "*.isl*" |
  Copy-Item -Destination $langStage.FullName -Force
Get-ChildItem -LiteralPath (Join-Path $source "www") -Filter "studio-*" -File |
  Copy-Item -Destination (Join-Path $stage "www") -Force
foreach ($locale in @("zh-CN", "fi", "fr", "ko", "ja", "es", "pt-BR", "de", "ru", "ar", "hi", "bn", "id", "vi")) {
  $catalog = Get-Content -LiteralPath (Join-Path $stage "www\studio-locale-$locale.json") -Raw -Encoding UTF8
  if ($catalog -notmatch '"Settings"\s*:\s*"[^"]+' -or $catalog -notmatch '"Interface language"\s*:\s*"[^"]+') {
    throw "Incomplete language pack: $locale"
  }
}
$out = (New-Item -ItemType Directory -Path $ReleaseDirectory -Force).FullName
$innoArgs = @("/Qp", "/O$out", "/DDependencyKitRoot=$kit", "/DReleaseCompression=lzma2/fast")
$fullName = "JSDMStudio_${version}_Windows_x64_Full_Offline"
if ($SmokeTest) {
  $fullName += "_test_only"
  $innoArgs += "/DInstallSmokeTest"
}
if (Test-Path -LiteralPath (Join-Path $out "$fullName.exe")) { throw "Build into a fresh release directory." }
& $Compiler @innoArgs "/F$fullName" (Join-Path $stage "installer\JSDMStudio_Full_Offline_Setup.iss")
if ($LASTEXITCODE -ne 0) { throw "Full Offline compiler exit: $LASTEXITCODE" }
$full = Get-Item -LiteralPath (Join-Path $out "$fullName.exe")
if ($full.Length -ge 2GB) { throw "The Full Offline EXE exceeds the per-asset size limit." }
if (-not $SmokeTest) {
  $advanced = (New-Item -ItemType Directory -Path (Join-Path $out "Windows_Advanced") -Force).FullName
  & $Compiler /Qp "/O$advanced" "/FJSDMStudio_${version}_Windows_x64_App_Only" (Join-Path $stage "installer\JSDMStudio_Setup.iss")
  if ($LASTEXITCODE -ne 0) { throw "App Only compiler exit: $LASTEXITCODE" }
}
$full | Select-Object FullName, Length
