; JSDMStudio_Setup.iss
; Build with Inno Setup Compiler (ISCC.exe)
; This installer packages the Shiny/JSDM Studio and creates desktop/start-menu shortcuts.

#define MyAppName "JSDM Studio"
#define MyAppVersion "0.4.8"
#define MyAppPublisher "Jiqi Gu"
#define MyAppURL "https://github.com/gujiqi/JSDM_Studio"
#define MyAppExeName "JSDMStudioLauncher.exe"

[Setup]
AppId={{D98C4A60-40A9-4C7F-8E3F-JSDMSTUDIO01}}
AppName={#MyAppName} App Only
AppVersion={#MyAppVersion}
AppPublisher={#MyAppPublisher}
AppPublisherURL={#MyAppURL}
AppSupportURL={#MyAppURL}
AppUpdatesURL={#MyAppURL}
DefaultDirName={localappdata}\JSDMStudio
DefaultGroupName={#MyAppName} App Only
AllowNoIcons=yes
OutputDir=output
OutputBaseFilename=JSDMStudio_Setup
Compression=lzma
SolidCompression=yes
WizardStyle=modern
PrivilegesRequired=lowest
ArchitecturesAllowed=x64os
ArchitecturesInstallIn64BitMode=x64os
MinVersion=10.0.19045
SetupLogging=yes
SetupIconFile=..\assets\JSDMStudio.ico
UninstallDisplayName={#MyAppName}
UninstallDisplayIcon={app}\assets\JSDMStudio.ico

#include "localization\setup-generated.iss"

[Tasks]
Name: "desktopicon"; Description: "{cm:CreateDesktopIcon}: JSDM Studio ({cm:WindowMode})"; GroupDescription: "{cm:AdditionalIcons}"
Name: "browsericon"; Description: "{cm:CreateDesktopIcon}: JSDM Studio ({cm:BrowserMode})"; GroupDescription: "{cm:AdditionalIcons}"


[Files]
Source: "..\*"; DestDir: "{app}"; Flags: ignoreversion recursesubdirs createallsubdirs; Excludes: "\config.yml,\runtimes\*,installer\output\*,installer\JSDMStudio_Setup.iss,installer\JSDMStudio_Full_Offline_Setup.iss,installer\build_installer.bat,installer\build_full_offline_installer.bat,output\*,docs\manual_assets\edge_profile\*,JSDMStudioLauncher.exe.WebView2\*,launcher_build\*,webview2_launcher\bin\*,webview2_launcher\obj\*,diagnostics\*,input\*,models\*,tables\*,plots\*,predictions\*,report\*,results\*,chains\*,missing_data\*,ordination\*,sensitivity\*,standard\*,*.log,*.err,*.out,*.tmp,*.pyc,*.pyo,tmp_*"
Source: "..\config.yml"; DestDir: "{app}"; Flags: onlyifdoesntexist uninsneveruninstall

[Icons]
Name: "{group}\JSDM Studio - Window Mode"; Filename: "{app}\JSDMStudioLauncher.exe"; WorkingDir: "{app}"; IconFilename: "{app}\assets\JSDMStudio.ico"; Comment: "Launch JSDM Studio in independent WebView2 window"
Name: "{group}\JSDM Studio - Browser Mode"; Filename: "{app}\Launch_in_default_browser.bat"; WorkingDir: "{app}"; IconFilename: "{app}\assets\JSDMStudio.ico"; Comment: "Launch JSDM Studio in default browser"
Name: "{group}\Repair R packages"; Filename: "{app}\Repair_packages.bat"; WorkingDir: "{app}"; IconFilename: "{app}\assets\JSDMStudio.ico"; Comment: "Install or repair required R packages"
Name: "{group}\Open startup log"; Filename: "{app}\Open_startup_log.bat"; WorkingDir: "{app}"; IconFilename: "{app}\assets\JSDMStudio.ico"; Comment: "Open startup log for troubleshooting"
Name: "{group}\Troubleshoot R"; Filename: "{app}\Troubleshoot_R.bat"; WorkingDir: "{app}"; IconFilename: "{app}\assets\JSDMStudio.ico"; Comment: "Check R installation"
Name: "{group}\Uninstall JSDM Studio"; Filename: "{uninstallexe}"
Name: "{autodesktop}\JSDM Studio"; Filename: "{app}\JSDMStudioLauncher.exe"; WorkingDir: "{app}"; IconFilename: "{app}\assets\JSDMStudio.ico"; Tasks: desktopicon; Comment: "Launch JSDM Studio in independent WebView2 window"
Name: "{autodesktop}\JSDM Studio Browser Mode"; Filename: "{app}\Launch_in_default_browser.bat"; WorkingDir: "{app}"; IconFilename: "{app}\assets\JSDMStudio.ico"; Tasks: browsericon; Comment: "Launch JSDM Studio in default browser"


[Code]
function InitializeSetup(): Boolean;
begin
  Result := SuppressibleMsgBox(
    CustomMessage('AppOnlyWarning'), mbConfirmation, MB_OKCANCEL, IDCANCEL) = IDOK;
end;
