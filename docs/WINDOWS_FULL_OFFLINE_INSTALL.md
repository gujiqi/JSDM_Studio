# JSDM Studio Full Offline Installation for Windows

Use the 0.4.8 Full Offline Edition on Windows x64. Use a maintained
Windows 11 installation where possible. The installer requires Windows
build 19045 or later; Windows 10 was not tested for this release. The
bundled Hmsc-HPC CPU backend requires an AVX-capable processor.

1. Select the 0.4.8 **Full Offline** EXE, not the smaller app-only installer.
2. Right-click the Full Offline EXE and choose **Run as
   administrator**.
3. Follow the wizard and keep it open. It can take several minutes while R
   packages, the Hmsc-HPC Python environment and the sjSDM CPU PyTorch backend
   are installed and validated.
4. Start JSDM Studio from the Start menu or the optional desktop shortcut.
   **Window Mode** needs WebView2; **Browser Mode** does not.

The installer is self-contained: no `.bin` companion files are required. It
only reports a successful installation after the final dependency preflight passes.
If a runtime requests a restart, the wizard prompts for one before first use.

R 4.5.3, JAGS 4.3.2, Python 3.10.11 and .NET Desktop 10 live in the
application directory. Setup does not run their system installers and
does not change global PATH. It installs the included Microsoft Visual C++
Redistributable only if the compatible version is missing. It attempts to
install the included WebView2 runtime when needed; if that is blocked,
Browser Mode remains available. Setup installs the prebuilt
pyhmsc wheel locally; no source build or CRAN/PyPI access takes place.
Users do not need RStudio, Rtools, Anaconda, CUDA, the .NET SDK or Inno Setup.
Allow at least 8 GB free on the installation drive and 3 GB on the drive
containing the Windows temporary directory. The drives may be different.

To recover from the old Python installer error 1603, close the earlier
setup and Studio, and run the current Full Offline installer. It does not
call Python MSI. Back up important inputs and results before an upgrade;
Setup preserves existing `config.yml`, `input` and `output`. There is
no need to uninstall the system runtimes first.

The final validation report is saved in `diagnostics` under the JSDM Studio
installation folder (normally `C:\Program Files\JSDMStudio\diagnostics`). A
failed prerequisite step is reported as a failed setup, not as a completed
installation.
