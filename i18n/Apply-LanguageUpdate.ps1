param([Parameter(Mandatory=$true)][string]$InstallDir, [switch]$Undo)
$ErrorActionPreference = 'Stop'
$root = (Resolve-Path -LiteralPath $InstallDir).Path
if (!(Test-Path -LiteralPath (Join-Path $root 'app.R') -PathType Leaf)) { throw 'Choose the Studio application directory containing app.R and www.' }
$www = Join-Path $root 'www'
$backup = Join-Path $root 'language-backup-0.4.8-20261128'
$manifest = @(Get-Content -LiteralPath (Join-Path $PSScriptRoot 'manifest.json') -Raw | ConvertFrom-Json)
function Digest($p) { return (Get-FileHash -LiteralPath $p -Algorithm SHA256).Hash }
if ($manifest.Count -ne 15 -or @($manifest.Name | Select-Object -Unique).Count -ne 15) { throw 'Incomplete manifest.' }
$pending = @()
foreach ($m in $manifest) {
  if ($m.Name -cnotmatch '^studio-(?:localization\.js|locale-(?:zh-CN|fi|fr|ko|ja|es|pt-BR|de|ru|ar|hi|bn|id|vi)\.json)$') { throw 'Unexpected file name.' }
  $dst = Join-Path $www $m.Name
  $installed = Digest $dst
  $old = $m.Before; $new = $m.After
  $source = Join-Path (Join-Path $PSScriptRoot 'www') $m.Name
  if ((Digest $source) -ne $new) { throw "Damaged update: $($m.Name)" }
  if ($Undo) { $source = Join-Path $backup $m.Name; $old = $m.After; $new = $m.Before }
  if ($installed -eq $new) { continue }
  if ($installed -ne $old) { throw "Unrecognised local version: $($m.Name). No changes made." }
  if ((Digest $source) -ne $new) { throw "Invalid source: $($m.Name)" }
  $pending += [pscustomobject]@{Item=$m;Source=$source;Destination=$dst; Expected=$new}
}
if (!$pending.Count) { Write-Output 'Already in the requested state.'; return }
if (!$Undo) {
  [IO.Directory]::CreateDirectory($backup) | Out-Null
  foreach($p in $pending) {
    $original = Join-Path $backup $p.Item.Name
    if (!(Test-Path -LiteralPath $original)) { [IO.File]::Copy($p.Destination,$original,$false) }
    if ((Digest $original) -ne $p.Item.Before) { throw "Backup mismatch: $original" }
  }
}
$touched = @()
try {
  foreach ($p in $pending) {
    $touched += $p
    [IO.File]::Copy($p.Source,$p.Destination,$true)
    if ((Digest $p.Destination) -ne $p.Expected) { throw "Verification failed: $($p.Item.Name)" }
  }
} catch {
  foreach ($p in $touched) {
    $rollback = if ($Undo) { Join-Path (Join-Path $PSScriptRoot 'www') $p.Item.Name } else { Join-Path $backup $p.Item.Name }
    [IO.File]::Copy($rollback,$p.Destination,$true)
  }
  throw
}
Write-Output "Verified $($pending.Count) files. Restart JSDM Studio and refresh any open browser tabs."
