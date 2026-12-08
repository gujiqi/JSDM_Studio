; JSDM Studio full offline installer.
; Build with build_full_offline_installer.bat. DependencyKitRoot is supplied at compile time.

#define MyAppName "JSDM Studio"
#define MyAppVersion "0.4.8"
#define MyAppPublisher "Jiqi Gu"
#define MyAppURL "https://github.com/gujiqi/JSDM_Studio"

#ifndef DependencyKitRoot
  #error "DependencyKitRoot must be supplied to ISCC."
#endif
#ifndef ReleaseCompression
  #define ReleaseCompression "lzma2/ultra64"
#endif

[Setup]
#ifdef InstallSmokeTest
AppId=JSDMStudio047Smoke
DefaultDirName={localappdata}\JSDMStudio047Smoke
PrivilegesRequired=lowest
Uninstallable=no
CreateUninstallRegKey=no
CloseApplications=no
#else
AppId={{D98C4A60-40A1-4C7F-8E3F-JSDMSTUDIOFULL01}}
DefaultDirName={autopf}\JSDMStudio
PrivilegesRequired=admin
#endif
AppName={#MyAppName} Full Offline Edition
AppVersion={#MyAppVersion}
AppPublisher={#MyAppPublisher}
AppPublisherURL={#MyAppURL}
AppSupportURL={#MyAppURL}
AppUpdatesURL={#MyAppURL}
DefaultGroupName={#MyAppName}
AllowNoIcons=yes
OutputDir=output
OutputBaseFilename=JSDMStudio_Full_Offline_Setup
Compression={#ReleaseCompression}
SolidCompression=yes
; Keep the user download simple: the full offline payload is packaged as one EXE.
; The build script verifies that the result remains below GitHub's 2 GiB asset limit.
DiskSpanning=no
WizardStyle=modern
ArchitecturesAllowed=x64os
ArchitecturesInstallIn64BitMode=x64os
MinVersion=10.0.19045
SetupLogging=yes
SetupIconFile=..\assets\JSDMStudio.ico
UninstallDisplayName={#MyAppName} Full Offline Edition
UninstallDisplayIcon={app}\assets\JSDMStudio.ico

#include "localization\setup-generated.iss"

[Tasks]
Name: "desktopicon"; Description: "{cm:CreateDesktopIcon}: JSDM Studio ({cm:WindowMode})"; GroupDescription: "{cm:AdditionalIcons}"
Name: "browsericon"; Description: "{cm:CreateDesktopIcon}: JSDM Studio ({cm:BrowserMode})"; GroupDescription: "{cm:AdditionalIcons}"

[Dirs]
; The application code is protected under Program Files. These are the only
; user-writable work areas needed for analyses and diagnostics.
Name: "{app}\input"; Permissions: users-modify
Name: "{app}\output"; Permissions: users-modify
Name: "{app}\diagnostics"; Permissions: users-modify

[Files]
Source: "..\*"; DestDir: "{app}"; Flags: ignoreversion recursesubdirs createallsubdirs; Excludes: "\config.yml,\runtimes\*,installer\output\*,installer\JSDMStudio_Setup.iss,installer\JSDMStudio_Full_Offline_Setup.iss,installer\build_installer.bat,installer\build_full_offline_installer.bat,output\*,docs\manual_assets\edge_profile\*,docs\paper_figures\*,manuscript_figures\*,JSDMStudioLauncher.exe.WebView2\*,launcher_build\*,webview2_launcher\bin\*,webview2_launcher\obj\*,diagnostics\*,input\*,models\*,tables\*,plots\*,predictions\*,report\*,results\*,chains\*,missing_data\*,ordination\*,sensitivity\*,standard\*,*.log,*.err,*.out,*.tmp,*.pyc,*.pyo,tmp_*"
Source: "..\config.yml"; DestDir: "{app}"; Flags: onlyifdoesntexist uninsneveruninstall
Source: "{#DependencyKitRoot}\windows_r\R-4.5.3\*"; DestDir: "{app}\runtimes\R-4.5.3"; Flags: ignoreversion recursesubdirs createallsubdirs
Source: "{#DependencyKitRoot}\windows_jags\JAGS-4.3.2\*"; DestDir: "{app}\runtimes\JAGS-4.3.2"; Flags: ignoreversion recursesubdirs createallsubdirs
; The remaining redistributables and package archives are already compressed.
Source: "{#DependencyKitRoot}\installers\vc_redist.x64.exe"; DestDir: "{tmp}\JSDMStudioPrerequisites\installers"; Flags: deleteafterinstall ignoreversion nocompression
Source: "{#DependencyKitRoot}\windows_python\python-3.10.11-amd64\*"; DestDir: "{app}\runtimes\python310"; Flags: ignoreversion recursesubdirs createallsubdirs
Source: "{#DependencyKitRoot}\installers\MicrosoftEdgeWebView2RuntimeInstallerX64.exe"; DestDir: "{tmp}\JSDMStudioPrerequisites\installers"; Flags: deleteafterinstall ignoreversion nocompression
Source: "{#DependencyKitRoot}\scripts\Install_R_Packages_Offline.R"; DestDir: "{tmp}\JSDMStudioPrerequisites\scripts"; Flags: deleteafterinstall ignoreversion
Source: "{#DependencyKitRoot}\scripts\Check_JSDMStudio_Windows_Dependencies.ps1"; DestDir: "{tmp}\JSDMStudioPrerequisites\scripts"; Flags: deleteafterinstall ignoreversion
Source: "{#DependencyKitRoot}\scripts\Install_JSDMStudio_Prerequisites.ps1"; DestDir: "{tmp}\JSDMStudioPrerequisites\scripts"; Flags: deleteafterinstall ignoreversion
Source: "{#DependencyKitRoot}\r_packages\*"; DestDir: "{tmp}\JSDMStudioPrerequisites\r_packages"; Flags: deleteafterinstall ignoreversion recursesubdirs createallsubdirs nocompression
Source: "{#DependencyKitRoot}\python_wheels\hmschpc_cpu\*"; DestDir: "{tmp}\JSDMStudioPrerequisites\python_wheels\hmschpc_cpu"; Flags: deleteafterinstall ignoreversion recursesubdirs createallsubdirs nocompression
Source: "{#DependencyKitRoot}\python_wheels\sjsdm_cpu\*"; DestDir: "{tmp}\JSDMStudioPrerequisites\python_wheels\sjsdm_cpu"; Flags: deleteafterinstall ignoreversion recursesubdirs createallsubdirs nocompression

#ifndef InstallSmokeTest
[Icons]
Name: "{group}\JSDM Studio - Window Mode"; Filename: "{app}\JSDMStudioLauncher.exe"; WorkingDir: "{app}"; IconFilename: "{app}\assets\JSDMStudio.ico"
Name: "{group}\JSDM Studio - Browser Mode"; Filename: "{app}\Launch_in_default_browser.bat"; WorkingDir: "{app}"; IconFilename: "{app}\assets\JSDMStudio.ico"
Name: "{group}\Open dependency diagnostics"; Filename: "{app}\diagnostics"; WorkingDir: "{app}"; IconFilename: "{app}\assets\JSDMStudio.ico"
Name: "{group}\Uninstall JSDM Studio"; Filename: "{uninstallexe}"
Name: "{autodesktop}\JSDM Studio"; Filename: "{app}\JSDMStudioLauncher.exe"; WorkingDir: "{app}"; IconFilename: "{app}\assets\JSDMStudio.ico"; Tasks: desktopicon
Name: "{autodesktop}\JSDM Studio Browser Mode"; Filename: "{app}\Launch_in_default_browser.bat"; WorkingDir: "{app}"; IconFilename: "{app}\assets\JSDMStudio.ico"; Tasks: browsericon

[Run]
Filename: "{app}\JSDMStudioLauncher.exe"; Description: "{cm:LaunchProgram,JSDM Studio}"; Flags: postinstall skipifsilent unchecked; Check: CanLaunch
#endif

[Code]
var
  DependencyPage: TOutputProgressWizardPage;
  PreflightPassed, PreflightFailed, RuntimeRequiresRestart: Boolean;
  PreflightMessage: String;

function NeedRestart: Boolean;
begin
  Result := RuntimeRequiresRestart;
end;

function CanLaunch: Boolean;
begin
  Result := PreflightPassed and not RuntimeRequiresRestart;
end;

function GetCustomSetupExitCode: Integer;
begin
  Result := 0;
  if PreflightFailed then Result := 21;
end;

procedure CurPageChanged(CurPageID: Integer);
begin
  if (CurPageID = wpFinished) and PreflightFailed then begin
    WizardForm.FinishedHeadingLabel.Caption := CustomMessage('NotReady');
    WizardForm.FinishedLabel.Caption := PreflightMessage;
    WizardForm.NextButton.Caption := SetupMessage(msgButtonFinish);
  end;
end;

procedure InitializeWizard;
begin
  DependencyPage := CreateOutputProgressPage(
    CustomMessage('Preparing'), CustomMessage('KeepOpen')
  );
end;

procedure CurStepChanged(CurStep: TSetupStep);
var
  ResultCode: Integer;
  Parameters: String;
  CompletionMarker: String;
  MarkerContents: AnsiString;
  FailureDetail: String;
  FailureLines: TArrayOfString;
begin
  if CurStep <> ssPostInstall then exit;

  DependencyPage.SetText(
    CustomMessage('Preparing'), CustomMessage('KeepOpen')
  );
  DependencyPage.SetProgress(0, 1);
  DependencyPage.Show;
  WizardForm.StatusLabel.Caption := CustomMessage('Preparing');
  Parameters := '-NoProfile -ExecutionPolicy Bypass -File "' +
    ExpandConstant('{tmp}\JSDMStudioPrerequisites\scripts\Install_JSDMStudio_Prerequisites.ps1') +
    '" -PayloadRoot "' + ExpandConstant('{tmp}\JSDMStudioPrerequisites') +
    '" -ProjectRoot "' + ExpandConstant('{app}') +
    '" -ReportDirectory "' + ExpandConstant('{app}\diagnostics') + '"';
  CompletionMarker := ExpandConstant('{app}\diagnostics\OFFLINE_PREREQUISITES_COMPLETE.txt');
  if FileExists(CompletionMarker) then DeleteFile(CompletionMarker);
  #ifdef InstallSmokeTest
  Parameters := Parameters + ' -SkipDesktopRuntime';
  #endif

  if (not Exec(ExpandConstant('{sys}\WindowsPowerShell\v1.0\powershell.exe'), Parameters, '', SW_HIDE, ewWaitUntilTerminated, ResultCode)) or
     (ResultCode <> 0) or
     (not LoadStringFromFile(CompletionMarker, MarkerContents)) or
     (Pos('preflight=passed', MarkerContents) = 0) or
     (Pos('runtime_layout=app_local_044', MarkerContents) = 0) then begin
    DependencyPage.Hide;
    FailureDetail := '';
    if LoadStringsFromFile(ExpandConstant('{app}\diagnostics\OFFLINE_PREREQUISITES_ERROR.txt'), FailureLines) then begin
      if GetArrayLength(FailureLines) > 0 then FailureDetail := FailureLines[0];
    end;
    PreflightFailed := True;
    PreflightMessage := CustomMessage('DependencyFailure') + #13#10 + ExpandConstant('{app}\diagnostics');
    if FailureDetail <> '' then PreflightMessage := PreflightMessage + #13#10#13#10 + FailureDetail;
    Log(PreflightMessage);
    SuppressibleMsgBox(PreflightMessage, mbError, MB_OK, IDOK);
    Exit;
  end;
  PreflightPassed := True;
  RuntimeRequiresRestart := Pos('restart_requested=True', MarkerContents) > 0;

  DependencyPage.SetProgress(1, 1);
  DependencyPage.SetText(
    CustomMessage('Passed'), ''
  );
  Sleep(800);
  DependencyPage.Hide;
  WizardForm.StatusLabel.Caption := CustomMessage('Passed');
end;
