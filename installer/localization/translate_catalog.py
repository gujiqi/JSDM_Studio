"""Build-time only: translate fixed Studio UI messages, never study data."""

import argparse
import csv
import hashlib
import json
import os
from pathlib import Path
import re
import unicodedata
import zipfile


HERE = Path(__file__).resolve().parent
SCRIPTS = {
    "zh-CN": r"[\u3400-\u9fff]", "ja": r"[\u3040-\u30ff\u3400-\u9fff]", "ko": r"[\uac00-\ud7a3]",
    "ru": r"[\u0400-\u04ff]", "ar": r"[\u0600-\u06ff]", "hi": r"[\u0900-\u097f]", "bn": r"[\u0980-\u09ff]",
}
ENGINES = r"Hmsc-HPC|HMSC-HPC|Hmsc|HMSC|jSDM|GJAM|gjam|spOccupancy|s-jSDM|sjSDM|boral"
TERMS = (
    r"PA|CA|CC|FC|CON|OC|CAT|DA|AOE|NNGP|GPP|JAGS|R|CPU|GPU|MCMC|ESS|PSRF|RAM|ZIP|CSV|PDF|PNG|"
    r"TRUE|FALSE|NA|NULL|NEWICK|Newick|PyTorch|TensorFlow|NumPy|R2jags|reticulate|BACI|ESS|"
    r"Lambda|Omega|Gamma|Beta|rho|Rho|CV|DNN|PREDICTX|lme4|Y|X|"
    r"binomial_probit|binomial_logit|probit|logit|poisson|binomial|gaussian|PGOcc|spPGOcc|msPGOcc|spMsPGOcc|"
    r"lfMsPGOcc|intPGOcc|svcPGOcc|sjSDM|waic|WAIC|AUC|RMSE|MAE|MAC|CRS|"
    r"MinMax|AdamW|Adamax|Nadam|RMSprop|SGD|ASGD|AccSGD|AdaBound|"
    r"nChains|nParallel|nNeighbours|studyDesign|XData|TrData|XFormula|TrFormula|XRRR|RRR|"
    r"check_failed|fit_failed|model_defined|fitted|0/1|0–1"
)
PROTECTED = re.compile(
    r"(?:https?://[^\s]+)"
    r"|(?:\b[A-Za-z][A-Za-z0-9.]*::[\w.]+)"
    r"|(?:\b[\w./-]+\.(?:csv|tsv|nwk|tre|tree|json|yaml|yml|rds|RDS|R|py|html|zip|log|txt)\b)"
    r"|(?:\b(?:[A-Za-z0-9]+[_\.]){1,}[A-Za-z0-9_]+\b)"
    r"|(?:\b[a-z]+[A-Z][A-Za-z0-9]+\b)"
    r"|(?:\b(?:JSDM Studio|Windows|macOS|Linux|" + ENGINES + "|" + TERMS + r")\b)"
    r"|(?:~\s*(?:\.\s*(?!\w)|[\w().+*: /|\-]+(?=\.\s|$)))"
)
# Skip opaque engine labels and ID-like values, but not short words such as “Fit”.
BARE_ID = re.compile(
    r"^(?:[A-Z][A-Z0-9]{1,}|[a-z]?\d+[a-z]?|[a-z]+[A-Z][\w.]+|"
    r"[A-Za-z]+(?:[_\.][A-Za-z0-9]+)+|(?:probit|logit|poisson|gaussian|sgd|"
    r"tanh|relu|sigmoid|softmax|identity|Rprop|tanhshrink|silu|exp|iid|linear|"
    r"count2|lognormal|binomial|logistic|negative.binomial))$"
)
MARK = re.compile(r"(?<![\w])Q\s*Z\s*(\d+)\s*Z\s*Q(?![\w])", re.I)
NUMBERS = re.compile(r"(?<![A-Za-z0-9_])\d+(?:[.,]\d+)*(?![A-Za-z0-9_])")


def read_reviewed():
    with (HERE / "reviewed.tsv").open(encoding="utf-8", newline="") as source:
        rows = csv.DictReader(source, delimiter="\t")
        reviewed = {loc: {} for loc in rows.fieldnames[1:]}
        for row in rows:
            key = row.pop("English")
            if None in row or any(not value for value in row.values()):
                raise ValueError(f"Incomplete review row: {key}")
            for loc, value in row.items():
                if key in reviewed[loc]:
                    raise ValueError(f"Duplicate review: {key}")
                reviewed[loc][key] = value
    for loc, table in reviewed.items():
        extra = HERE / f"reviewed-{loc}.json"
        if extra.exists():
            patch = json.loads(extra.read_text(encoding="utf-8"))
            if any(not isinstance(value, str) or not value.strip() for value in patch.values()):
                raise ValueError(f"Invalid locale overrides: {loc}")
            table.update(patch)
    return reviewed


def normal(value):
    return " ".join(value.strip().split())


def letter_case_raw(key):
    plain = PROTECTED.sub(" ", key)
    return not re.search(r"[A-Za-z]{2}", plain) or BARE_ID.fullmatch(key) or key.startswith(("http", "https"))


def protect(key):
    terms = []
    def sub(match):
        terms.append(match[0])
        return f"QZ{len(terms) - 1}ZQ"
    return PROTECTED.sub(sub, key), terms


def restore(value, terms):
    used = []
    def sub(match):
        index = int(match[1])
        if index >= len(terms):
            return match[0]
        used.append(index)
        return terms[index]
    result = MARK.sub(sub, value)
    return result if sorted(used) == list(range(len(terms))) else None


def clean(value):
    return normal(re.sub(r"[\u200b\u202a-\u202e\u2066-\u2069\ufffd]", "", value))


def number_signature(value):
    value = value.replace("٫", ".").replace("٬", ",").replace("，", ",").replace("．", ".")
    for digit in set(value):
        try:
            value = value.replace(digit, str(unicodedata.decimal(digit)))
        except ValueError:
            pass
    return sorted(re.sub(r"[.,]", "", v) for v in NUMBERS.findall(value))


def acceptable(source, value, locale):
    if not value or len(value) > len(source) * 4 + 30 or value == source or MARK.search(value):
        return False
    if locale in SCRIPTS and not re.search(SCRIPTS[locale], value):
        return False
    if number_signature(source) != number_signature(value):
        return False
    for match in PROTECTED.finditer(source):
        if match[0].strip() not in value:
            return False
    return True


def dump(path, obj):
    temp = path.with_suffix(path.suffix + ".part")
    temp.write_text(json.dumps(obj, ensure_ascii=False, sort_keys=True, indent=2) + "\n", encoding="utf-8")
    temp.replace(path)


def load_model(args):
    if os.name == "nt" and args.cuda_dlls:
        os.environ["PATH"] = str(args.cuda_dlls) + os.pathsep + os.environ["PATH"]
        global dll_handle
        dll_handle = os.add_dll_directory(str(args.cuda_dlls))
    import ctranslate2 as ct
    from transformers import AutoTokenizer

    if not (args.converted / "model.bin").is_file():
        checkpoint = args.model / "pytorch_model.bin"
        if not zipfile.is_zipfile(checkpoint):
            raise ValueError("Expected a modern zipped PyTorch checkpoint from the pinned model.")
        expected = args.model_sha256
        check = hashlib.sha256()
        with checkpoint.open("rb") as stream:
            for block in iter(lambda: stream.read(4 * 1024 * 1024), b""):
                check.update(block)
        if check.hexdigest() != expected:
            raise ValueError("Model SHA-256 does not match the published checkpoint.")
        os.environ["TORCH_FORCE_WEIGHTS_ONLY_LOAD"] = "1"

        class M2MConverter(ct.converters.TransformersConverter):
            def load_model(self, model_class, model_name_or_path, **kwargs):
                model = super().load_model(model_class, model_name_or_path, **kwargs)
                # Older CUDA 11 wheels expect scaling on the encoder/decoder.
                for layer in (model.model.encoder, model.model.decoder):
                    if not hasattr(layer, "embed_scale"):
                        layer.embed_scale = layer.embed_tokens.embed_scale
                return model

        M2MConverter(str(args.model)).convert(str(args.converted), quantization="int8")
    tokenizer = AutoTokenizer.from_pretrained(str(args.model), local_files_only=True, src_lang="en")
    translator = ct.Translator(str(args.converted), device=args.device, inter_threads=1, intra_threads=8)
    return translator, tokenizer


def translate(translator, tokenizer, keys, locale, protect_terms=True):
    lang = {"zh-CN": "zh", "pt-BR": "pt"}.get(locale, locale)
    prefix = tokenizer.lang_code_to_token[lang]
    tokenized, metadata = [], []
    for key in keys:
        prefix_match = re.match(r"^([1-9]\. )(.+)$", key)
        step, sentence = prefix_match.groups() if prefix_match else ("", key)
        template, terms = protect(sentence) if protect_terms else (sentence, [])
        tokenized.append(tokenizer.convert_ids_to_tokens(tokenizer.encode(template)))
        metadata.append((step, terms))
    results = translator.translate_batch(
        tokenized, target_prefix=[[prefix]] * len(keys), beam_size=2, max_batch_size=1536,
        batch_type="tokens", max_input_length=400, max_decoding_length=260,
    )
    for key, result, (step, terms) in zip(keys, results, metadata, strict=True):
        tokens = result.hypotheses[0]
        text = tokenizer.decode(tokenizer.convert_tokens_to_ids(tokens[1:] if tokens[:1] == [prefix] else tokens),
                                skip_special_tokens=True)
        text = restore(clean(text), terms)
        formatted = (step + text) if text else None
        if formatted and locale == "pt-BR":
            formatted = re.sub(r"\bficheiro(s?)\b", r"arquivo\1", formatted, flags=re.I)
        if formatted and acceptable(key, formatted, locale):
            yield key, formatted


def main():
    p = argparse.ArgumentParser(__doc__)
    p.add_argument("--input", type=Path, action="append", required=True)
    p.add_argument("--out", type=Path, required=True)
    p.add_argument("--report", type=Path, required=True)
    p.add_argument("--model", type=Path)
    p.add_argument("--model-sha256")
    p.add_argument("--converted", type=Path)
    p.add_argument("--device", choices=("cpu", "cuda"), default="cpu")
    p.add_argument("--cuda-dlls", type=Path)
    p.add_argument("--locale")
    p.add_argument("--reviewed-only", action="store_true")
    p.add_argument("--release-review", action="store_true",
                   help="Retain screened short UI text plus reviewed technical statements.")
    args = p.parse_args()
    if args.release_review and not args.reviewed_only:
        p.error("--release-review requires --reviewed-only and screened input catalogs")
    reviewed = read_reviewed()
    keys = sorted({normal(key) for file in args.input for key in json.loads(file.read_text(encoding="utf-8-sig"))})
    base_keys = {key for key in keys if not letter_case_raw(key)}
    args.out.mkdir(parents=True, exist_ok=True)
    report = {}
    if not args.reviewed_only:
        translator, tokenizer = load_model(args)
    for locale, overrides in reviewed.items():
        if args.locale and args.locale != locale:
            continue
        path = args.out / f"studio-locale-{locale}.json"
        p_keys = base_keys | overrides.keys()
        retained = json.loads(path.read_text(encoding="utf-8")) if path.exists() else {}
        messages = {key: text for key, text in retained.items() if key in p_keys and acceptable(key, text, locale)}
        if args.release_review:
            messages = {
                key: text for key, text in messages.items()
                if len(key) <= 96 and (
                    len(key.split()) <= 10 or
                    not re.search(r"(?i)required|optional|default|must|do not|not a|only|derived|when", key)
                ) and not (
                    locale == "zh-CN" and
                    re.search(r"engine|export", key, re.I) and re.search(r"发动机|出口", text)
                )
            }
        messages.update(overrides)
        work = sorted(p_keys - messages.keys(), key=len)
        if not args.reviewed_only:
            for start in range(0, len(work), 320):
                batch = work[start : start + 320]
                messages.update(translate(translator, tokenizer, batch, locale))
                retry = [key for key in batch if key not in messages and PROTECTED.search(key)]
                if retry:
                    messages.update(translate(translator, tokenizer, retry, locale, protect_terms=False))
                print(f"{locale}: {min(start + len(batch), len(work))}/{len(work)} evaluated", flush=True)
        dump(path, messages)
        report[locale] = {
            "translated": len(messages), "eligible": len(p_keys), "reviewed_overrides": len(overrides),
            "english_fallback": sorted(p_keys - messages.keys()),
        }
        dump(args.report, report)
        print(f"{locale}: {len(messages)} localized, {len(p_keys - messages.keys())} English fallbacks", flush=True)


if __name__ == "__main__":
    main()
