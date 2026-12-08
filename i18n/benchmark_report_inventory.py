"""Inventory the emitted benchmark report prose and machine-readable schemas."""

import csv
import hashlib
from html.parser import HTMLParser
import json
from pathlib import Path
import re
import sys


class ReportText(HTMLParser):
    headings = {"title", "h1", "h2", "p"}

    def __init__(self, source):
        super().__init__(convert_charrefs=True)
        self.prose = []
        self.tables = 0
        self.current = None
        self.feed(source)
        self.close()

    def handle_starttag(self, tag, attrs):
        if tag in self.headings:
            self.current = []
        if tag == "pre":
            self.tables += 1

    def handle_data(self, data):
        if self.current is not None:
            self.current.append(data)

    def handle_endtag(self, tag):
        if tag in self.headings and self.current is not None:
            self.prose.append("".join(self.current))
            self.current = None


def sha256(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def main(simulated, observed, target):
    www = Path(__file__).resolve().parents[1] / "www"
    registry = json.loads((www / "studio-benchmark-results.json").read_text(encoding="utf-8"))
    packs = {
        file.stem.removeprefix("studio-locale-"): json.loads(file.read_text(encoding="utf-8"))
        for file in sorted(www.glob("studio-locale-*.json"))
    }
    assert len(packs) == 14

    def coverage(keys):
        return [
            {"source": k, "missing": [locale for locale, pack in packs.items() if pack.get(k, k) == k]}
            for k in dict.fromkeys(keys)
            if k
        ]

    def html(root, relative):
        file = root / relative
        parsed = ReportText(file.read_text(encoding="utf-8"))
        prose = [
            re.sub(r"^Generating structure: (probit_latent|logit_occupancy_detection)[.]",
                   "Generating structure: {structure}.", re.sub(r"^Generated: .*$", "Generated:", heading))
            for heading in parsed.prose
        ]
        return {"file": relative, "sha256": sha256(file), "prose": coverage(prose),
                "rawPreformattedTables": parsed.tables}

    def plain(root, relative):
        file = root / relative
        return {"file": relative, "sha256": sha256(file),
                "prose": coverage(file.read_text(encoding="utf-8").splitlines())}

    def table(root, relative, *descriptive):
        file = root / relative
        with file.open(encoding="utf-8-sig", newline="") as stream:
            reader = csv.DictReader(stream)
            columns = reader.fieldnames
            rows = list(reader)
        assert columns and all(k in columns for k in descriptive)
        headers = [registry["headers"].get(c, "table:" + c) for c in columns]
        return {"file": relative, "sha256": sha256(file), "rows": len(rows), "columns": columns,
                "candidateHeaders": coverage(headers),
                "ownedProse": coverage(row[k] for row in rows for k in descriptive)}

    report = {
        "scope": "Exact catalog misses are review candidates; matching text does not prove accurate translation.",
        "simulated": {
            "root": str(simulated),
            "presentation": [
                html(simulated, "06_compare_models/compare_models_report.html"),
                html(simulated, "07_reports/master_report.html"),
            ],
            "tables": [
                table(simulated, "06_compare_models/comparable_results_matrix.csv", "note"),
                table(simulated, "06_compare_models/compare_models_summary.csv"),
                table(simulated, "04_unified_standard_results/model_status_matrix.csv"),
            ],
        },
        "observed": {
            "root": str(observed),
            "presentation": [plain(observed, "07_reports/README.txt")],
            "tables": [
                table(observed, "06_compare_models/comparability_rules.csv", "comparison_rule"),
                table(observed, "06_compare_models/universal_benchmark_comparison.csv"),
                table(observed, "04_unified_standard_results/engine_status_matrix.csv"),
            ],
        },
    }
    target.write_text(json.dumps(report, ensure_ascii=False, indent=2) + "\n", encoding="utf-8")


if __name__ == "__main__":
    main(*(Path(value).resolve(strict=i < 2) for i, value in enumerate(sys.argv[1:])))
