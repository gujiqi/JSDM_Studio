param(
  [Parameter(Mandatory=$true)][string]$AuditedInstall,
  [Parameter(Mandatory=$true)][string]$Stage
)
$ErrorActionPreference = 'Stop'
$base = (Resolve-Path -LiteralPath $AuditedInstall).Path
if (Test-Path -LiteralPath $Stage) { throw 'Use a fresh staging directory.' }
if (!(Test-Path -LiteralPath (Join-Path $base 'diagnostics/OFFLINE_PREREQUISITES_COMPLETE.txt'))) {
  throw 'Provide the isolated, dependency-verified installation.'
}
$target = (New-Item -ItemType Directory -Path $Stage).FullName
foreach ($directory in 'assets','docs','examples','external_packages','installer','R','tests','webview2_launcher','workflow_scripts','workflow_templates','www') {
  $original = Join-Path $base $directory
  if (!(Test-Path -LiteralPath $original -PathType Container)) { throw "Missing application folder: $directory" }
  & robocopy $original (Join-Path $target $directory) /E /R:1 /W:1 /NJH /NJS /NP /NFL /NDL /XD bin obj edge_profile __pycache__ .git /XF *.log *.err *.out *.tmp *.pyc
  if ($LASTEXITCODE -ge 8) { throw "Staging copy failed: $directory ($LASTEXITCODE)" }
}
foreach ($directory in 'cs','de','es','fr','it','ja','ko','pl','pt-BR','ru','tr','zh-Hans','zh-Hant') {
  $original = Join-Path $base $directory
  if (Test-Path -LiteralPath $original -PathType Container) {
    Copy-Item -LiteralPath $original -Destination $target -Recurse
  }
}
Get-ChildItem -LiteralPath $base -File | Where-Object {
  $_.Extension -in '.dll','.bat','.R','.sh','.md','.txt' -or
  $_.Name -in 'config.yml','JSDMStudioLauncher.exe','createdump.exe',
    'JSDMStudioLauncher.deps.json','JSDMStudioLauncher.runtimeconfig.json'
} | Copy-Item -Destination $target
# These non-destructive support shortcuts are not in the full install.
$src = (Resolve-Path -LiteralPath (Join-Path $PSScriptRoot '..')).Path
foreach ($shortcut in 'Repair_packages.bat','Troubleshoot_R.bat') {
  $candidate = Join-Path $src $shortcut
  if (Test-Path -LiteralPath $candidate -PathType Leaf) { Copy-Item -LiteralPath $candidate -Destination $target }
}
Write-Output "Staged Windows application: $target"
