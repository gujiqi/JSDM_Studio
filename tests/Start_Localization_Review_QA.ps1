param(
    [Parameter(Mandatory)][string]$AuditedInstall,
    [Parameter(Mandatory)][string]$StageRoot,
    [Parameter(Mandatory)][string]$EvidenceDirectory,
    [Parameter(Mandatory)][ValidatePattern('^[a-z][a-z0-9-]+$')][string]$Batch,
    [Parameter(Mandatory)][ValidateRange(1024,65535)][int]$Port,
    [ValidateSet('Default','NoPython','MissingModules')][string]$PreflightFixture = 'Default'
)

$ErrorActionPreference = 'Stop'
$source = Split-Path $PSScriptRoot -Parent
$listener = [System.Net.Sockets.TcpListener]::new([System.Net.IPAddress]::Loopback, $Port)
try {
    $listener.ExclusiveAddressUse = $true
    $listener.Start()
} catch {
    throw "Cannot bind to loopback port ${Port}: $($_.Exception.Message)"
} finally {
    $listener.Stop()
}
$runtime = Join-Path $AuditedInstall 'runtimes'
if (-not (Test-Path -LiteralPath (Join-Path $runtime 'R-4.5.3/bin/x64/Rscript.exe'))) {
    throw "The verified QA installation does not contain the Windows R runtime."
}
if (-not (Test-Path -LiteralPath $EvidenceDirectory -PathType Container)) {
    throw "Evidence directory does not exist."
}

& (Join-Path $source 'installer/Stage_Windows_Localization.ps1') -AuditedInstall $AuditedInstall -Stage $StageRoot
$stagedRuntime = Join-Path $StageRoot 'runtimes'
if ($PreflightFixture -eq 'Default') {
    New-Item -ItemType Junction -Path $stagedRuntime -Target $runtime | Out-Null
} else {
    New-Item -ItemType Directory -Path $stagedRuntime | Out-Null
    New-Item -ItemType Junction -Path (Join-Path $stagedRuntime 'JAGS-4.3.2') -Target (Join-Path $runtime 'JAGS-4.3.2') | Out-Null
    $stagedR = Join-Path $stagedRuntime 'R-4.5.3'
    $testedR = Join-Path $runtime 'R-4.5.3'
    if ($PreflightFixture -eq 'MissingModules') {
        # Use a real R library without rjags and a real Python without site-packages.
        New-Item -ItemType Directory -Path $stagedR | Out-Null
        Copy-Item -LiteralPath (Join-Path $testedR 'bin') -Destination $stagedR -Recurse
        Get-ChildItem -LiteralPath $testedR -Directory | Where-Object Name -NotIn 'bin','library' |
            ForEach-Object { New-Item -ItemType Junction -Path (Join-Path $stagedR $_.Name) -Target $_.FullName | Out-Null }
        $lib = Join-Path $stagedR 'library'
        New-Item -ItemType Directory -Path $lib | Out-Null
        Get-ChildItem -LiteralPath (Join-Path $testedR 'library') -Directory | Where-Object Name -NE 'rjags' |
            ForEach-Object { New-Item -ItemType Junction -Path (Join-Path $lib $_.Name) -Target $_.FullName | Out-Null }
        $testedPython = Join-Path $runtime 'python310'
        $stagedPython = Join-Path $stagedRuntime 'python310'
        $pythonLib = Join-Path $stagedPython 'Lib'
        New-Item -ItemType Directory -Path $pythonLib -Force | Out-Null
        Get-ChildItem -LiteralPath $testedPython -File | Copy-Item -Destination $stagedPython
        New-Item -ItemType Junction -Path (Join-Path $stagedPython 'DLLs') -Target (Join-Path $testedPython 'DLLs') | Out-Null
        Get-ChildItem -LiteralPath (Join-Path $testedPython 'Lib') -File | Copy-Item -Destination $pythonLib
        Get-ChildItem -LiteralPath (Join-Path $testedPython 'Lib') -Directory |
            Where-Object Name -NotIn 'site-packages','__pycache__' |
            ForEach-Object { New-Item -ItemType Junction -Path (Join-Path $pythonLib $_.Name) -Target $_.FullName | Out-Null }
    } else {
        New-Item -ItemType Junction -Path $stagedR -Target $testedR | Out-Null
    }
}
foreach ($file in 'app.R','run_shiny_backend.R') {
    Copy-Item -LiteralPath (Join-Path $source $file) -Destination $StageRoot -Force
}
foreach ($runner in 'workflow_scripts/universal_benchmark_runner.R','workflow_scripts/hmschpc_runner.py') {
    Copy-Item -LiteralPath (Join-Path $source $runner) -Destination (Join-Path $StageRoot $runner) -Force
}
Get-ChildItem -LiteralPath (Join-Path $source 'www') -File -Filter 'studio-*' |
    Copy-Item -Destination (Join-Path $StageRoot 'www') -Force
Get-ChildItem -LiteralPath (Join-Path $source 'R') |
    Copy-Item -Destination (Join-Path $StageRoot 'R') -Recurse -Force

$qaTemp = Join-Path $StageRoot 'qa-temp'
New-Item -ItemType Directory -Path $qaTemp | Out-Null
$outLog = Join-Path $EvidenceDirectory "$Batch-stdout.log"
$errLog = Join-Path $EvidenceDirectory "$Batch-stderr.log"
$environment = @{
    TMPDIR = $qaTemp
    JSDM_STUDIO_PREFERENCES_FILE = (Join-Path $StageRoot 'qa-preferences.json')
}
foreach ($name in 'LC_ALL','LC_COLLATE','LC_CTYPE','LC_MONETARY','LC_TIME','LANG','LANGUAGE') {
    $environment[$name] = $null
}
if ($PreflightFixture -ne 'Default') {
    $environment.PATH = Join-Path $env:WINDIR 'System32'
    $environment.LOCALAPPDATA = Join-Path $StageRoot 'qa-localappdata'
    New-Item -ItemType Directory -Path $environment.LOCALAPPDATA | Out-Null
    $environment.PYTHONDONTWRITEBYTECODE = '1'
    foreach ($name in 'RETICULATE_PYTHON','JSDM_HMSCHPC_PYTHON','PYTHONPATH','PYTHONHOME','R_LIBS','R_LIBS_USER','R_LIBS_SITE') {
        $environment[$name] = $null
    }
}
$before = @{}
try {
    foreach ($entry in $environment.GetEnumerator()) {
        $before[$entry.Key] = [Environment]::GetEnvironmentVariable($entry.Key, 'Process')
        [Environment]::SetEnvironmentVariable($entry.Key, $entry.Value, 'Process')
    }
    $process = Start-Process -FilePath (Join-Path $StageRoot 'runtimes/R-4.5.3/bin/x64/Rscript.exe') `
        -ArgumentList 'run_shiny_backend.R',"$Port",'--browser','--no-open' -WorkingDirectory $StageRoot `
        -WindowStyle Hidden -RedirectStandardOutput $outLog -RedirectStandardError $errLog -PassThru
} finally {
    foreach ($entry in $before.GetEnumerator()) {
        [Environment]::SetEnvironmentVariable($entry.Key, $entry.Value, 'Process')
    }
}
$url = "http://127.0.0.1:$Port/"
for ($i = 0; $i -lt 30; $i++) {
    if ($process.HasExited) {
        Get-Content -LiteralPath $errLog
        throw "QA backend exited with code $($process.ExitCode)."
    }
    try {
        $status = (Invoke-WebRequest -Uri $url -TimeoutSec 2 -UseBasicParsing).StatusCode
    } catch {
        Start-Sleep -Milliseconds 400
        continue
    }
    if ($status -eq 200) {
        [pscustomobject]@{ Url = $url; ProcessId = $process.Id; StageRoot = $StageRoot; StdErr = $errLog }
        return
    }
}
throw "QA backend process $($process.Id) did not respond at $url; check $errLog."
