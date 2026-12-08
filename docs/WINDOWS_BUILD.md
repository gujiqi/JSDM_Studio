# Build Windows installers

Prepare an audited app-only staging directory containing the application
source, examples, built-in resources and launcher. Exclude previous setup
EXEs, user uploads, result directories, diagnostics and browser profiles.
Do not point the build at an installed copy or the active working tree.

For 0.4.4, publish the self-contained x64 launcher with a .NET 10 SDK:

```powershell
dotnet publish webview2_launcher/JSDMStudioLauncher.csproj -c Release -r win-x64 --self-contained true -p:RuntimeFrameworkVersion=10.0.15 -o <launcher-staging-folder>
```

Copy the publish output into the audited stage, including
`WebView2Loader.dll` and the Windows Desktop runtime files. Then run
`installer/build_full_offline_installer.bat` with three paths: app stage,
offline dependency kit, and a new release directory. The kit must contain
the extracted private R, JAGS and CPython runtimes, the offline R binary
repository and both CPU wheel sets. See
[runtime provenance](WINDOWS_RUNTIME_PROVENANCE.md).

The build emits the full offline EXE and a separate App Only installer
for advanced users. To test Setup without registering over an existing
installation, add `-SmokeTest` to `Build_Windows_Setups.ps1`; the test EXE
uses an isolated identifier, skips machine dependency installations and
must not be distributed.
