"""Refresh the app and launchers in an audited platform ZIP without rebuilding vendor binaries."""

import argparse
import copy
import hashlib
import json
from pathlib import Path, PurePosixPath
import zipfile


def add_file(archive, source, name):
    content = source.read_bytes()
    executable = source.suffix in {".command", ".sh"}
    if executable or source.suffix in {".R", ".md", ".txt", ".py"}:
        content = content.replace(b"\r\n", b"\n")
    info = zipfile.ZipInfo(name)
    info.create_system = 3
    info.external_attr = (0o100755 if executable else 0o100644) << 16
    archive.writestr(info, content, compress_type=zipfile.ZIP_DEFLATED, compresslevel=1)


def digest(member):
    checksum = hashlib.sha256()
    for chunk in iter(lambda: member.read(1024 * 1024), b""):
        checksum.update(chunk)
    return checksum.hexdigest()


def repack(base, project, output, kind):
    mac = kind != "linux"
    kit = "JSDMStudio_macOS/" if mac else ""
    app = kit + "JSDMStudio/"
    platform = project / "installer/platforms"
    replacements = {
        app + rel: project / rel
        for rel in (
            "app.R", "run_shiny_backend.R", "Launch_in_browser.sh", "README.md",
            "workflow_scripts/universal_benchmark_runner.R",
            "workflow_scripts/public_maximum_upload_case_suite.R",
            "workflow_scripts/public_trait_phylogeny_model_audit.R",
            "docs/LOCALIZATION.md",
            "docs/WORKBENCH_0_4.md", "docs/RELEASE_INSTALLATION.md",
            "docs/WINDOWS_FULL_OFFLINE_INSTALL.md", "assets/JSDMStudio.ico",
            "assets/JSDMStudio_logo.png",
        )
    }
    replacements.update({
        app + "R/" + source.name: source
        for source in (project / "R").glob("*.R") if source.is_file()
    })
    replacements.update({
        app + "www/" + source.name: source
        for source in (project / "www").glob("studio-*") if source.is_file()
    })
    for locale in ("zh-CN", "fi", "fr", "ko", "ja", "es", "pt-BR", "de", "ru", "ar", "hi", "bn", "id", "vi"):
        catalog = replacements[app + f"www/studio-locale-{locale}.json"]
        strings = json.loads(catalog.read_text(encoding="utf-8"))
        if not strings.get("Settings") or not strings.get("Interface language"):
            raise ValueError(f"Incomplete language pack: {locale}")
    for name in (
        "Install_JSDM_Studio.command", "Launch_JSDM_Studio.command",
        "macos_runtime.sh", "install_macos_r_packages.R", "INSTALL_MACOS.md",
        "verify_posix_runtime.R", "INSTALL_LINUX.md",
        "install_linux_r_packages.R", "requirements-linux-cpu.txt",
    ):
        replacements[app + "installer/platforms/" + name] = platform / name
    if mac:
        for name in ("Install_JSDM_Studio.command", "Launch_JSDM_Studio.command", "INSTALL_MACOS.md"):
            replacements[kit + name] = platform / name
    else:
        for name in ("Install_JSDM_Studio_Linux.sh", "INSTALL_LINUX.md"):
            replacements[app + name] = platform / name

    manifest_name = kit + "dependencies/SHA256SUMS.txt"
    dep_records = []
    partial = output.with_suffix(".zip.partial")
    if partial.exists() or output.exists():
        raise FileExistsError(f"Do not overwrite an existing release: {output}")
    with zipfile.ZipFile(base) as old, zipfile.ZipFile(
        partial, "x", compression=zipfile.ZIP_DEFLATED, compresslevel=1
    ) as new:
        for entry in old.infolist():
            name = entry.filename
            path = PurePosixPath(name)
            if path.is_absolute() or ".." in path.parts or "\\" in name:
                raise ValueError(f"Unsafe archive entry: {name}")
            if name in replacements or name == manifest_name:
                continue
            if name.startswith((app + "www/param_", app + "www/engine_")) or name == app + "www/jsdm_workflow.svg":
                continue
            if name.startswith(app + "User_Installation_Guide_Required.md"):
                continue
            if entry.is_dir():
                new.writestr(copy.copy(entry), b"")
                continue
            with old.open(entry) as src, new.open(copy.copy(entry), "w") as dst:
                # Package managers validate the original archives; keep their bytes intact.
                checksum = hashlib.sha256()
                remember = mac and name.startswith(kit + "dependencies/")
                for chunk in iter(lambda: src.read(1024 * 1024), b""):
                    dst.write(chunk)
                    if remember:
                        checksum.update(chunk)
                if remember:
                    dep_records.append((name[len(kit + "dependencies/"):], checksum.hexdigest()))
        for name, source in replacements.items():
            add_file(new, source, name)
        if mac:
            names = {name for name, _ in dep_records}
            if not {
                f"installers/R-4.5.3-{kind}.pkg", "installers/JAGS-4.3.2.pkg",
                "installers/python-3.10.11-macos11.pkg",
                "requirements-hmschpc-cpu-macos.txt", "requirements-sjsdm-cpu-macos.txt",
            } <= names:
                raise ValueError(f"The {kind} dependency bundle is incomplete.")
            new.writestr(manifest_name, "".join(f"{sha}  {name}\n" for name, sha in sorted(dep_records)))

    with zipfile.ZipFile(partial) as final:
        bad = final.testzip()
        if bad:
            raise ValueError(f"ZIP integrity failure: {bad}")
        if len(final.namelist()) != len(set(final.namelist())):
            raise ValueError("Duplicate archive paths")
        if mac:
            for name, sha in dep_records:
                with final.open(kit + "dependencies/" + name) as member:
                    if digest(member) != sha:
                        raise ValueError(f"Payload checksum mismatch: {name}")
        for name in replacements:
            if name.endswith((".command", ".sh")) and not final.getinfo(name).external_attr & (0o111 << 16):
                raise ValueError(f"Executable permissions not preserved: {name}")
    partial.rename(output)
    print(f"{output}: ZIP verified, {len(dep_records)} dependency hashes")


if __name__ == "__main__":
    parser = argparse.ArgumentParser()
    parser.add_argument("--base", type=Path, required=True)
    parser.add_argument("--project", type=Path, required=True)
    parser.add_argument("--output", type=Path, required=True)
    parser.add_argument("--kind", choices=("arm64", "x86_64", "linux"), required=True)
    args = parser.parse_args()
    repack(args.base, args.project, args.output, args.kind)
