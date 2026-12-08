# Windows full offline runtime sources

JSDM Studio 0.4.4 packages the unmodified Windows x64 runtime files from
the following distributions. It does not execute the R, JAGS, CPython
or .NET system installers.

| Runtime | Binary source | Corresponding source/version |
|---|---|---|
| R 4.5.3 | [CRAN Windows base](https://cran.r-project.org/bin/windows/base/old/4.5.3/) | [R-4.5.3 source](https://cran.r-project.org/src/base/R-4/R-4.5.3.tar.gz), GPL |
| JAGS 4.3.2 | [JAGS 4.x Windows releases](https://sourceforge.net/projects/mcmc-jags/files/JAGS/4.x/Windows/) | [JAGS-4.3.2 source](https://sourceforge.net/projects/mcmc-jags/files/JAGS/4.x/Source/JAGS-4.3.2.tar.gz/download), GPL-2 |
| CPython 3.10.11 | [PSF NuGet package](https://www.nuget.org/packages/python/3.10.11) | [Python 3.10.11 source and licence](https://www.python.org/downloads/release/python-31011/) |
| .NET Desktop 10.0.15 | [Microsoft .NET 10 distribution](https://dotnet.microsoft.com/en-us/download/dotnet/10.0) | [Windows Forms](https://github.com/dotnet/winforms/tree/v10.0.15), [Runtime](https://github.com/dotnet/runtime/tree/v10.0.15) |

The R installer SHA256 is
`768ae31bb0b6056def5b1a9789a7dc49306bd037d69b0a99cdd90183aa0c1a31`.
The JAGS installer SHA256 is
`197f3b32f35462fdbbb566035f459bade6c61207fb2bada265be1504c0fa414f`.
The CPython package SHA256 is
`7c6f99b160a36a7e09492dfcff2b0a3a60bb5229ca44cdcc3ecb32871a6144d0`.

R packages retain their version, authorship and license declarations;
source releases are available through the relevant [CRAN](https://cran.r-project.org/)
current or archive directories. Python wheels retain their distribution
metadata and license notices; consult the specified version on
[PyPI](https://pypi.org/) or the
[PyTorch CPU wheel index](https://download.pytorch.org/whl/cpu).
The Hmsc-HPC source and license are in `external_packages/hmsc-hpc-main`.
The Visual C++ and WebView2 installers are Microsoft redistributables.
