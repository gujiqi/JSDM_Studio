"""Conservative screening of AI-drafted text before it can enter the app."""

import argparse
from difflib import SequenceMatcher
import json
from pathlib import Path
import re

from translate_catalog import (
    acceptable, clean, dump, letter_case_raw, load_model, normal, number_signature, read_reviewed,
)


NEGATIONS = r"\b(?:no|not|never|neither|without|cannot|can't|don't|doesn't|shouldn't|isn't|except|unless)\b"
CRITICAL = {
    "convergence": r"converg",
    "residual": r"residu|remaining (?:association|variation)",
    "latent": r"latent|unobserved|hidden",
    "covariance": r"covarian",
    "correlation": r"correlat",
    "inference": r"inferen|statistical conclusion",
    "conditional": r"condition|provided that|given that",
    "phylogeny": r"phylogen|evolutionary (?:tree|relationship)",
    "posterior": r"posterior",
    "likelihood": r"likelihood",
    "variance": r"varian",
    "validation": r"validat",
    "tree": r"\btree",
    "traits": r"trait|characteristic|feature|attribute",
    "quantile": r"quantil",
    "detection probability": r"probability of detect|detection probability",
    "occupancy probability": r"probability of (?:occupan|presenc)|(?:occupancy|presence) probability",
    "false absence": r"false absence|false negative",
}
SITE_WRONG = {
    "zh-CN": r"网站|网页", "fi": r"sivust|verkkosivu", "fr": r"site[s]? web|page[s]? web",
    "ko": r"웹사이트|웹 사이트|사이트에 게시", "ja": r"ウェブサイト|ホームページ",
    "es": r"sitio[s]? web|página[s]? web", "pt-BR": r"página[s]? da web|sítio[s]? web",
    "de": r"Website|Webseite", "ru": r"веб.сайт|интернет.сайт",
    "ar": r"موقع ويب|صفحة ويب", "hi": r"वेबसाइट", "bn": r"ওয়েবসাইট", "id": r"situs web",
    "vi": r"trang web|website",
}
STOP = set("a an the with by of for to from and or is are be as your this that those these in on at".split())
FROZEN_EXTRA = {
    "Normal", "Probit", "Logit", "Log", "None (not applicable)", "FULL", "Full (all neighbours)",
}


def terms(text):
    pieces = re.findall(r"[a-z0-9_]{2,}", text.lower())
    result = set()
    for word in pieces:
        if word in STOP:
            continue
        if len(word) > 4 and word.endswith("ies"):
            word = word[:-3] + "y"
        elif len(word) > 3 and word.endswith("s"):
            word = word[:-1]
        result.add(word[:5])
    return result


def check_pair(source, candidate, back, locale):
    a, b = source.lower(), back.lower()
    if not acceptable(source, candidate, locale):
        return False
    if number_signature(source) != number_signature(back):
        return False
    if bool(re.search(NEGATIONS, a)) != bool(re.search(NEGATIONS, b)):
        return False
    if re.search(r"\bsite[s]?\b", a) and not re.search(r"\bweb\b", a):
        if re.search(SITE_WRONG[locale], candidate, re.I) or re.search(r"web ?site|web ?page", b):
            return False
    if any(term in a and not re.search(required, b) for term, required in CRITICAL.items()):
        return False
    original, reverse = terms(a), terms(b)
    if not original or not reverse:
        return False
    if SequenceMatcher(None, a, b).ratio() >= .88:
        return True
    shared = len(original & reverse)
    threshold = .69 if len(original) < 7 else .77
    return 2 * shared / (len(original) + len(reverse)) >= threshold


def backtranslate(translator, tokenizer, phrases, locale):
    tokenizer.src_lang = {"zh-CN": "zh", "pt-BR": "pt"}.get(locale, locale)
    prefix = tokenizer.lang_code_to_token["en"]
    inputs = [tokenizer.convert_ids_to_tokens(tokenizer.encode(phrase)) for phrase in phrases]
    result = translator.translate_batch(inputs, target_prefix=[[prefix]] * len(phrases),
                                        beam_size=2, max_batch_size=1536,
                                        batch_type="tokens", max_decoding_length=260)
    for entry in result:
        yield clean(tokenizer.decode(tokenizer.convert_tokens_to_ids(entry.hypotheses[0]),
                                     skip_special_tokens=True))


def main():
    parser = argparse.ArgumentParser(__doc__)
    parser.add_argument("--input", type=Path, action="append", required=True)
    parser.add_argument("--draft", type=Path, required=True)
    parser.add_argument("--improved", type=Path)
    parser.add_argument("--out", type=Path, required=True)
    parser.add_argument("--report", type=Path, required=True)
    parser.add_argument("--model", type=Path, required=True)
    parser.add_argument("--model-sha256")
    parser.add_argument("--converted", type=Path, required=True)
    parser.add_argument("--device", choices=("cpu", "cuda"), default="cpu")
    parser.add_argument("--cuda-dlls", type=Path)
    args = parser.parse_args()
    reviewed = read_reviewed()
    sorted_english = sorted({normal(key) for file in args.input for key in json.loads(file.read_text(encoding="utf-8-sig"))})
    eligible = {key for key in sorted_english if not letter_case_raw(key) and key not in FROZEN_EXTRA}
    translator, tokenizer = load_model(args)
    args.out.mkdir(parents=True, exist_ok=True)
    report = {}
    for locale, approved in reviewed.items():
        filename = f"studio-locale-{locale}.json"
        candidate_file = args.draft / filename
        draft = json.loads(candidate_file.read_text(encoding="utf-8"))
        if args.improved and (args.improved / filename).exists():
            draft.update(json.loads((args.improved / filename).read_text(encoding="utf-8")))
        keys = sorted((eligible & draft.keys()) - approved.keys(), key=len)
        accepted = dict(approved)
        for start in range(0, len(keys), 384):
            chunk = keys[start : start + 384]
            backwards = backtranslate(translator, tokenizer, [draft[key] for key in chunk], locale)
            for key, back in zip(chunk, backwards, strict=True):
                if check_pair(key, draft[key], back, locale):
                    accepted[key] = draft[key]
        dump(args.out / filename, accepted)
        report[locale] = {
            "interface_strings": len(eligible | approved.keys()), "localized": len(accepted),
            "terminology_overrides": len(approved), "english_fallback": sorted(eligible - accepted.keys()),
        }
        dump(args.report, report)
        print(f"{locale}: {len(accepted)} localized, {len(eligible - accepted.keys())} English fallbacks", flush=True)


if __name__ == "__main__":
    main()
