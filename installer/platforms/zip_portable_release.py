"""Archive a staged portable release, preserving launch-script permissions."""

import argparse
import shutil
import stat
from pathlib import Path
from zipfile import ZIP_DEFLATED, ZIP_STORED, ZipFile, ZipInfo


def archive_release(folder: Path, destination: Path) -> None:
    compressed_types = {".gz", ".tgz", ".zip", ".whl", ".pkg", ".png",
                        ".jpeg", ".jpg", ".pdf", ".docx", ".rds", ".rdata"}
    temporary = destination.with_suffix(".partial.zip")
    with ZipFile(temporary, "x", allowZip64=True) as archive:
        for source in sorted(folder.rglob("*")):
            if not source.is_file():
                continue
            entry = ZipInfo.from_file(source, source.relative_to(folder.parent).as_posix())
            entry.create_system = 3
            suffix = source.suffix.lower()
            mode = 0o755 if suffix in {".command", ".sh"} else 0o644
            entry.external_attr = (stat.S_IFREG | mode) << 16
            entry.compress_type = ZIP_STORED if suffix in compressed_types else ZIP_DEFLATED
            with source.open("rb") as input_file, archive.open(entry, "w") as output_file:
                shutil.copyfileobj(input_file, output_file, length=1048576)
    temporary.replace(destination)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("folder", type=Path)
    parser.add_argument("destination", type=Path)
    args = parser.parse_args()
    if not args.folder.is_dir():
        parser.error(f"Release folder does not exist: {args.folder}")
    archive_release(args.folder.resolve(), args.destination.resolve())
