"""Exercise the POSIX source overlay without assembling release installers."""

from pathlib import Path
from runpy import run_path
from tempfile import TemporaryDirectory, gettempdir
from unittest import TestCase, main
from zipfile import ZipFile


PROJECT = Path(__file__).resolve().parents[2]
REPACK = run_path(str(PROJECT / "installer/platforms/repack_posix_installer.py"))["repack"]


class ApplicationOverlayTest(TestCase):
    def test_latest_runtime_modules_and_registry_replace_the_base(self):
        for kind in ("linux", "arm64", "x86_64"):
            with self.subTest(kind=kind), TemporaryDirectory(prefix="jsdm-overlay-") as temp:
                directory = Path(temp).resolve()
                self.assertEqual(directory.parent, Path(gettempdir()).resolve())
                kit = "" if kind == "linux" else "JSDMStudio_macOS/"
                app = kit + "JSDMStudio/"
                base = directory / "fixture.zip"
                output = directory / "overlay.zip"
                with ZipFile(base, "w") as archive:
                    archive.writestr(app + "R/studio_localization.R", b"obsolete fixture")
                    archive.writestr(app + "www/studio-benchmark-results.json", b"{}")
                    if kind != "linux":
                        for dependency in (
                            f"installers/R-4.5.3-{kind}.pkg", "installers/JAGS-4.3.2.pkg",
                            "installers/python-3.10.11-macos11.pkg",
                            "requirements-hmschpc-cpu-macos.txt", "requirements-sjsdm-cpu-macos.txt",
                        ):
                            archive.writestr(kit + "dependencies/" + dependency, b"dummy vendor data")
                REPACK(base, PROJECT, output, kind)
                with ZipFile(output) as archive:
                    names = set(archive.namelist())
                    self.assertIn(app + "R/benchmark_input_contract.R", names)
                    for source in (PROJECT / "R").glob("*.R"):
                        relative = app + "R/" + source.name
                        self.assertEqual(archive.read(relative), source.read_bytes().replace(b"\r\n", b"\n"), relative)
                    for resource in ("www/studio-benchmark-results.json", "www/studio-benchmark-filters.js"):
                        self.assertEqual(archive.read(app + resource), (PROJECT / resource).read_bytes())


if __name__ == "__main__":
    main()
