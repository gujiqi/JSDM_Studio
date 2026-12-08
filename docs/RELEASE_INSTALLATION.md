# Installing JSDM Studio 0.4.8

| Platform | Package to use | How to launch |
|---|---|---|
| Windows x64 | `JSDMStudio_0.4.8_Windows_x64_Full_Offline.exe` | Start menu: Window Mode or Browser Mode |
| macOS Apple Silicon | `JSDMStudio_0.4.8_macOS_Apple_Silicon_Offline.zip` | `~/Applications/JSDM Studio.command` |
| macOS Intel | `JSDMStudio_0.4.8_macOS_Intel_Offline.zip` | `~/Applications/JSDM Studio.command` |
| Ubuntu 24.04 LTS x86_64 | `JSDMStudio_0.4.8_Linux_Browser.zip` | `bash Launch_in_browser.sh` |

Check the file against the release's SHA256 list before installing. In the
application, use the top language selector or the [Settings panel](LOCALIZATION.md).

- **Windows:** Follow [Windows Full Offline Installation](WINDOWS_FULL_OFFLINE_INSTALL.md).
  App Only is an advanced option and does not install model dependencies.
- **macOS:** Extract the matching ZIP and run `Install_JSDM_Studio.command`
  from the extracted directory. The kit contains the analysis dependencies;
  macOS may request an administrator password for its system packages.
  See [macOS installation](../installer/platforms/INSTALL_MACOS.md).
- **Linux:** From the extracted project, run
  `bash Install_JSDM_Studio_Linux.sh --check` to inspect requirements.
  This edition downloads dependencies from the network. See
  [Linux installation](../installer/platforms/INSTALL_LINUX.md).

macOS and Linux open the local application in your browser. Leave the
terminal running while you use Studio. Archive inspection is not a
substitute for installation and engine testing on a clean system.
