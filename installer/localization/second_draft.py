"""Improve missed UI translations using a local Hunyuan translation server."""

import argparse
from concurrent.futures import ThreadPoolExecutor, as_completed
import json
from pathlib import Path
import re
import urllib.request

from translate_catalog import acceptable, clean, dump, normal, read_reviewed


LANGUAGES = {
    "zh-CN": "Simplified Chinese", "fr": "French", "ko": "Korean", "ja": "Japanese", "es": "Spanish",
    "pt-BR": "Brazilian Portuguese", "de": "German", "ru": "Russian", "ar": "Arabic",
    "hi": "Hindi", "bn": "Bengali", "id": "Indonesian", "vi": "Vietnamese",
}
GLOSSARY = {
    "zh-CN": "样点 (sampling site)、性状 (species trait)、占据 (occupancy)、检出 (detection)、收敛 (convergence)、残差关联 (residual association)、协变量 (covariate)。",
    "fr": "site d'échantillonnage (site), trait (species trait), occupation (occupancy), détection (detection), convergence, association résiduelle, covariable.",
    "ko": "조사 지점 (site), 형질 (trait), 점유 (occupancy), 검출 (detection), 수렴 (convergence), 잔차 연관 (residual association), 공변량 (covariate).",
    "ja": "調査地点 (site)、形質 (trait)、占有 (occupancy)、検出 (detection)、収束 (convergence)、残差関連 (residual association)、共変量 (covariate)。",
    "es": "sitio de muestreo, rasgo, ocupación, detección, convergencia, asociación residual, covariable.",
    "pt-BR": "local de amostragem, traço da espécie, ocupação, detecção, convergência, associação residual, covariável.",
    "de": "Probenahmestandort, Artmerkmal, Vorkommen, Nachweis, Konvergenz, residuale Assoziation, Kovariate.",
    "ru": "точка отбора проб, признак вида, заселённость, обнаружение, сходимость, остаточная ассоциация, ковариата.",
    "ar": "موقع أخذ العينات، سمة النوع، الإشغال، الكشف، التقارب، الارتباط المتبقي، متغير مصاحب.",
    "hi": "नमूना स्थल, प्रजातीय लक्षण, अधिभोग, पहचान, अभिसरण, अवशिष्ट संबंध, सहचर।",
    "bn": "নমুনা স্থান, প্রজাতির বৈশিষ্ট্য, উপস্থিতি, শনাক্তকরণ, অভিসৃতি, অবশিষ্ট সম্পর্ক, সহচলক।",
    "id": "lokasi pengambilan sampel, sifat spesies, okupansi, deteksi, konvergensi, asosiasi residual, kovariat.",
    "vi": "địa điểm lấy mẫu, đặc tính loài, chiếm cứ, phát hiện, hội tụ, liên hệ phần dư, biến đồng biến.",
}


def request(batch, loc, endpoint):
    data = "\n".join(f"{i}. {key}" for i, key in enumerate(batch, 1))
    target = LANGUAGES[loc]
    if loc == "zh-CN":
        prompt = (
            "请将以下物种分布建模软件的英文界面文本逐条译为简体中文。原编号、顺序、数值、"
            "文件名、公式和软件包名称必须保留。只按原顺序输出编号和译文，不解释。"
            "采样对象是生态学样点，不是网站。术语：" + GLOSSARY[loc] + "\n\n" + data
        )
    else:
        prompt = (
            f"Translate these numbered ecological statistics UI strings into {target}. "
            "A site is a sampling location, not a website. Retain the item numbers, example numbers, "
            "file names, scientific abbreviations and literal code. Return only numbered translations in order. "
            f"Ecology terms, in order: {GLOSSARY[loc]}\n\n{data}"
        )
    body = {
        "messages": [{"role": "user", "content": prompt}], "temperature": 0,
        "max_tokens": min(950, 100 + sum(len(s) for s in batch) // 2),
    }
    req = urllib.request.Request(endpoint, json.dumps(body, ensure_ascii=False).encode(),
                                 {"Content-Type": "application/json"})
    with urllib.request.urlopen(req, timeout=150) as response:
        text = json.load(response)["choices"][0]["message"]["content"]
    matches = list(re.finditer(r"(?m)^\s*(\d{1,2})[.．:：)）]\s*", text))
    if len(matches) != len(batch) or [int(m[1]) for m in matches] != list(range(1, len(batch) + 1)):
        return {}
    result = {}
    for i, key in enumerate(batch):
        end = matches[i + 1].start() if i + 1 < len(matches) else len(text)
        value = clean(text[matches[i].end():end])
        if acceptable(key, value, loc):
            result[key] = value
    return result


def priority(text):
    critical = re.search(r"(?i)latent|convergen|occupan|detection|phylogen|coefficient|residual|estimand|trait|association|scale", text)
    return (2 if len(text) < 100 else 0) + (1 if critical else 0)


def partition(keys):
    batch, size = [], 0
    for key in keys:
        if batch and (len(batch) == 22 or size + len(key) > 1400):
            yield batch
            batch, size = [], 0
        batch.append(key)
        size += len(key)
    if batch:
        yield batch


def main():
    parser = argparse.ArgumentParser(__doc__)
    parser.add_argument("--report", type=Path, required=True)
    parser.add_argument("--out", type=Path, required=True)
    parser.add_argument("--limit", type=int, default=450)
    parser.add_argument("--workers", type=int, default=12)
    args = parser.parse_args()
    reviewed = read_reviewed()
    missing = json.loads(args.report.read_text(encoding="utf-8"))
    args.out.mkdir(parents=True, exist_ok=True)
    piles, jobs = {}, []
    for loc in LANGUAGES:
        path = args.out / f"studio-locale-{loc}.json"
        pile = json.loads(path.read_text(encoding="utf-8")) if path.exists() else {}
        piles[loc] = pile
        keys = [normal(x) for x in missing[loc]["english_fallback"]
                if x not in reviewed[loc] and x not in pile]
        keys.sort(key=lambda key: (-priority(key), len(key), key))
        jobs.extend((loc, batch) for batch in partition(keys[: args.limit]))
    print(f"{len(jobs)} second-pass translation batches", flush=True)
    with ThreadPoolExecutor(max_workers=args.workers) as pool:
        running = {pool.submit(request, batch, loc, "http://127.0.0.1:4284/v1/chat/completions"): loc
                   for loc, batch in jobs}
        for index, future in enumerate(as_completed(running), 1):
            loc = running[future]
            try:
                piles[loc].update(future.result())
            except (OSError, ValueError, KeyError) as error:
                print(f"{loc} draft batch not used: {error}", flush=True)
                continue
            dump(args.out / f"studio-locale-{loc}.json", piles[loc])
            if index % 25 == 0 or index == len(jobs):
                print(f"Second pass {index}/{len(jobs)}, {sum(len(p) for p in piles.values())} candidates", flush=True)


if __name__ == "__main__":
    main()
