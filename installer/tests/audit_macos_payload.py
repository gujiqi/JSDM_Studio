"""Check the released macOS kit without installing it (requires packaging)."""

import argparse
from collections import defaultdict
from email.parser import BytesParser
import hashlib
import io
import json
from pathlib import PurePosixPath
import re
import stat
import struct
import tarfile
import zipfile

from packaging.markers import default_environment
from packaging.requirements import Requirement
from packaging.specifiers import SpecifierSet
from packaging.tags import compatible_tags, cpython_tags, mac_platforms
from packaging.utils import canonicalize_name, parse_wheel_filename


ROOT = "JSDMStudio_macOS/"
DEPS = ROOT + "dependencies/"
MACOS_FLOOR = (14, 0)
SYSTEM_R = set("""
    R base boot class cluster codetools compiler datasets foreign graphics grDevices grid
    KernSmooth lattice MASS Matrix methods mgcv nlme nnet parallel rpart spatial splines
    stats stats4 survival tcltk tools utils
""".split())


def audit_python(kit, arch, wheel_paths):
    platforms = list(mac_platforms(MACOS_FLOOR, arch))
    tags = set(cpython_tags((3, 10), platforms=platforms))
    tags.update(compatible_tags((3, 10), interpreter="cp310", platforms=platforms))
    environment = dict(default_environment(), sys_platform="darwin", os_name="posix",
                       platform_system="Darwin", platform_machine=arch, platform_release="23.0.0",
                       platform_version="Darwin Kernel Version 23.0.0", python_version="3.10",
                       python_full_version="3.10.11", implementation_version="3.10.11",
                       implementation_name="cpython", platform_python_implementation="CPython")
    wheels = {}
    for path in wheel_paths:
        name, version, _, wheel_tags = parse_wheel_filename(PurePosixPath(path).name)
        assert wheel_tags & tags, f"{arch}: incompatible wheel {path}"
        assert name not in wheels, f"{arch}: multiple candidates for {name}"
        with zipfile.ZipFile(io.BytesIO(kit.read(path))) as wheel:
            metadata_path, = (p for p in wheel.namelist()
                              if p.count("/") == 1 and p.endswith(".dist-info/METADATA"))
            metadata = BytesParser().parsebytes(wheel.read(metadata_path))
        assert name == canonicalize_name(metadata["Name"])
        assert str(version) == metadata["Version"]
        assert SpecifierSet(metadata.get("Requires-Python", "")).contains("3.10.11"), path
        wheels[name] = version, [Requirement(spec) for spec in metadata.get_all("Requires-Dist", [])]

    pending = [Requirement("setuptools"), Requirement("wheel")]
    for name in ("requirements-hmschpc-cpu-macos.txt", "requirements-sjsdm-cpu-macos.txt"):
        for line in kit.read(DEPS + name).decode("utf-8").splitlines():
            spec = line.split("#", 1)[0].strip()
            if spec:
                requirement = Requirement(spec)
                if requirement.marker is None or requirement.marker.evaluate(dict(environment, extra="")):
                    pending.append(requirement)

    resolved = defaultdict(set)
    while pending:
        requirement = pending.pop()
        name = canonicalize_name(requirement.name)
        assert name in wheels, f"{arch}: missing Python dependency {requirement}"
        version, requirements = wheels[name]
        assert requirement.specifier.contains(version), f"{arch}: {version} does not satisfy {requirement}"
        extras = {"", *requirement.extras} - resolved[name]
        resolved[name].update(extras)
        for extra in extras:
            pending.extend(req for req in requirements
                           if req.marker is None or req.marker.evaluate(dict(environment, extra=extra)))
    return len(resolved)


def audit_r_object(contents, arch, label):
    header = contents.read(32)
    assert header[:4] == b"\xcf\xfa\xed\xfe", label
    _, cpu, _, _, n_commands, size, _, _ = struct.unpack("<8I", header)
    assert cpu == {"arm64": 0x100000C, "x86_64": 0x1000007}[arch], label
    commands = contents.read(size)
    at = 0
    for _ in range(n_commands):
        command, length = struct.unpack_from("<II", commands, at)
        if command in (0x32, 0x24):  # LC_BUILD_VERSION, LC_VERSION_MIN_MACOSX
            encoded = struct.unpack_from("<I", commands, at + (12 if command == 0x32 else 8))[0]
            version = encoded >> 16, (encoded >> 8) & 0xFF
            assert version <= MACOS_FLOOR, f"{label}: requires macOS {version}"
        at += length


def audit_r(kit, r_paths, arch):
    descriptions = {}
    for path in r_paths:
        found_description = False
        with kit.open(path) as source, tarfile.open(fileobj=source, mode="r|gz") as binary:
            for member in binary:
                if member.name.count("/") == 1 and member.name.endswith("/DESCRIPTION"):
                    metadata = BytesParser().parsebytes(binary.extractfile(member).read())
                    descriptions[metadata["Package"]] = metadata
                    found_description = True
                if member.isfile() and "/libs/" in member.name and ".dSYM/" not in member.name \
                        and member.name.endswith((".so", ".dylib")):
                    audit_r_object(binary.extractfile(member), arch, member.name)
            assert found_description, f"Missing DESCRIPTION: {path}"
    roots = set(re.findall(r'"([A-Za-z][A-Za-z0-9.]*)"',
                           kit.read(ROOT + "JSDMStudio/installer/platforms/verify_posix_runtime.R")
                           .decode("utf-8").split("failed <-", 1)[0]))
    assert roots <= descriptions.keys(), roots - descriptions.keys()
    assert descriptions["sjSDM"]["Version"] == "1.0.7"
    missing = {}
    for name, meta in descriptions.items():
        for field in ("Depends", "Imports", "LinkingTo"):
            for entry in meta.get(field, "").split(","):
                if not entry.strip():
                    continue
                parts = re.fullmatch(r"\s*([\w.]+)\s*(?:\((>=|<=|==|>|<)\s*([0-9.-]+)\))?\s*", entry)
                assert parts, (name, entry)
                dep, op, bound = parts.groups()
                if dep not in SYSTEM_R and dep not in descriptions:
                    missing.setdefault(dep, set()).add(name)
                version = "4.5.3" if dep == "R" else descriptions[dep]["Version"] if dep in descriptions else None
                if op and version:
                    assert SpecifierSet(op + bound.replace("-", ".")).contains(version.replace("-", ".")), (name, entry, version)
    assert not missing, f"Missing R dependencies: {missing}"
    return len(descriptions)


def audit(path, arch):
    with zipfile.ZipFile(path) as kit:
        entries = {entry.filename: entry for entry in kit.infolist() if not entry.is_dir()}
        checksums = {}
        for line in kit.read(DEPS + "SHA256SUMS.txt").decode("utf-8").splitlines():
            digest, relative = line.split(maxsplit=1)
            checksums[DEPS + relative.removeprefix("*").removeprefix("./")] = digest
        assert set(checksums) == {n for n in entries if n.startswith(DEPS)} - {DEPS + "SHA256SUMS.txt"}
        for name, expected in checksums.items():
            with kit.open(name) as data:
                assert hashlib.file_digest(data, "sha256").hexdigest() == expected, name
        for relative in ("Install_JSDM_Studio.command", "Launch_JSDM_Studio.command", "JSDMStudio/Launch_in_browser.sh"):
            assert entries[ROOT + relative].external_attr >> 16 & stat.S_IXUSR, relative
        assert {n for n in checksums if n.endswith(".pkg")} == {
            DEPS + "installers/" + name
            for name in ("JAGS-4.3.2.pkg", "python-3.10.11-macos11.pkg", f"R-4.5.3-{arch}.pkg")
        }
        assert ROOT + "JSDMStudio/external_packages/hmsc-hpc-main/pyhmsc/__init__.py" in entries
        assert ROOT + "JSDMStudio/R/benchmark_input_contract.R" in entries
        assert ROOT + "JSDMStudio/www/studio-benchmark-filters.js" in entries
        locale_paths = [name for name in entries if "/www/studio-locale-" in name and name.endswith(".json")]
        assert len(locale_paths) == 14, locale_paths
        registry = json.loads(kit.read(ROOT + "JSDMStudio/www/studio-file-preview-roles.json"))
        roles = {role for group in registry.values() for _, role in group.values()}
        assert len(registry) == 7 and roles
        benchmark = json.loads(kit.read(ROOT + "JSDMStudio/www/studio-benchmark-results.json"))
        result_labels = set(benchmark["headers"].values())
        result_labels.update(label for columns in benchmark["values"].values() for label in columns.values())
        result_labels.update(
            item["label"]
            for prefixes in benchmark.get("prefixLabels", {}).values()
            for item in prefixes.values()
        )
        assert result_labels
        for locale_path in locale_paths:
            catalog = json.loads(kit.read(locale_path))
            missing = {label for label in roles | result_labels if not catalog.get(label)}
            assert not missing, (locale_path, missing)
        nr = audit_r(kit, [name for name in checksums if name.endswith(".tgz")], arch)
        np = audit_python(kit, arch, [name for name in checksums if name.endswith(".whl")])
    print(f"MACOS_PAYLOAD_OK {arch}: {len(checksums)} verified files; {nr} R packages; {np} resolved Python packages; 14 locale catalogs")


if __name__ == "__main__":
    parser = argparse.ArgumentParser()
    parser.add_argument("archive")
    parser.add_argument("arch", choices=("arm64", "x86_64"))
    args = parser.parse_args()
    audit(args.archive, args.arch)
