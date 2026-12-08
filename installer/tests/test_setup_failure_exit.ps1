param([Parameter(Mandatory = $true)][string]$ScratchDirectory)

$ErrorActionPreference = "Stop"
if (Test-Path -LiteralPath $ScratchDirectory) { throw "Use a fresh test directory." }
$work = (New-Item -ItemType Directory -Path $ScratchDirectory).FullName
$fixture = (Resolve-Path -LiteralPath (Join-Path $PSScriptRoot "preflight_failure_fixture.ps1")).Path
$production = Get-Content -LiteralPath (Join-Path $PSScriptRoot "..\JSDMStudio_Full_Offline_Setup.iss") -Raw
$code = [regex]::Match($production, '(?ms)^\[Code\]\s.*$').Value
if (-not $code) { throw "Installer code not found." }
$script = @"
[Setup]
AppId=JSDMStudio047PreflightFailureFixture
AppName=JSDM Studio Preflight Failure Fixture
AppVersion=0.4.7
DefaultDirName={localappdata}\JSDMStudio047PreflightFailureFixture
PrivilegesRequired=lowest
Uninstallable=no
CreateUninstallRegKey=no
OutputBaseFilename=preflight-failure
#include "localization\setup-generated.iss"
[Dirs]
Name: "{app}\diagnostics"
[Files]
Source: "$fixture"; DestDir: "{tmp}\JSDMStudioPrerequisites\scripts"; DestName: "Install_JSDMStudio_Prerequisites.ps1"; Flags: deleteafterinstall
$code
"@
$file = Join-Path $work "test.iss"
Copy-Item -LiteralPath (Join-Path $PSScriptRoot '..\localization') -Destination $work -Recurse
[IO.File]::WriteAllText($file, $script)
$compiler = "${env:ProgramFiles(x86)}\Inno Setup 6\ISCC.exe"
$compileLog = & $compiler "/O$work" /DInstallSmokeTest $file
if ($LASTEXITCODE -ne 0) { throw "Failure fixture did not compile." }
if ($compileLog -match 'Will use the English message') { throw 'Installer has missing translated wizard messages.' }
foreach ($language in 'english','chinese','finnish','french','korean','japanese','spanish','brazilian','german','russian','arabic','hindi','bengali','indonesian','vietnamese') {
$setup = Start-Process -FilePath (Join-Path $work "preflight-failure.exe") -ArgumentList @(
  "/LANG=$language",
  "/VERYSILENT", "/SUPPRESSMSGBOXES", "/NORESTART", "/SP-",
  ('/DIR="' + (Join-Path $work 'fixture install') + '"'),
  ('/LOG="' + (Join-Path $work "$language.log") + '"')
) -Wait -PassThru -WindowStyle Hidden
if ($setup.ExitCode -ne 21) { throw "Expected dependency failure exit 21; got $($setup.ExitCode)." }
$catalog = Get-Content -LiteralPath (Join-Path $work 'localization\setup-generated.iss') -Encoding UTF8
$failureKey = "$language.DependencyFailure="
$expected = ($catalog | Where-Object { $_.StartsWith($failureKey) }).Substring($failureKey.Length)
if (!(Select-String -LiteralPath (Join-Path $work "$language.log") -SimpleMatch -Pattern $expected -Quiet)) {
  throw "Expected localised failure text for $language."
}
if (Test-Path -LiteralPath (Join-Path $work "fixture install\diagnostics\OFFLINE_PREREQUISITES_COMPLETE.txt")) {
  throw "The failed fixture created a success marker."
}
Write-Output "OFFLINE_FAILURE_EXIT_OK: exit=21, no success marker"
}
