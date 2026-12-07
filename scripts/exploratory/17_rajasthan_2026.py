# /// script
# requires-python = ">=3.11"
# dependencies = [
#   "pandas==2.3.3", "pyarrow==23.0.1", "scikit-learn==1.8.0",
#   "indic-transliteration==2.3.82",
# ]
# ///
"""Link 2026 GP-head returns and score names for aggregate comparisons."""
import argparse
import hashlib
import json
import re
import unicodedata
from functools import lru_cache
from pathlib import Path

import numpy as np
import pandas as pd
from indic_transliteration import sanscript
from sklearn.feature_extraction.text import TfidfVectorizer
from sklearn.linear_model import LogisticRegression
from sklearn.metrics import brier_score_loss, roc_auc_score
from sklearn.model_selection import GroupKFold
from sklearn.pipeline import make_pipeline

ROOT = Path(__file__).resolve().parents[2]
OUT = ROOT / "data/inferred/rajasthan_2026"
RELEASE = ROOT.parent / "local_elections_rajasthan/data/release"
HASHES = {
    "2020/sarpanch_candidate_events": (
        "83e66e172059217b558276048d9e0b2b" "e1fd6cf32716eef746bbe5578837f005"
    ),
    "2020/sarpanch_winner_events": (
        "f33b1288167c9d6eb40b9a393edba918" "77b7a29c9c9e8b958918f4497c80e72b"
    ),
    "2026/sarpanch_winners": (
        "3f4f162a3c6c15f8b233d9438800b53c" "09f85ee3c8f3dec163f57fa5f6cf6854"
    ),
}


@lru_cache(maxsize=None)
def latin(name):
    if pd.isna(name):
        return ""
    name = sanscript.transliterate(
        str(name), sanscript.DEVANAGARI, sanscript.IAST
    )
    name = "".join(
        c
        for c in unicodedata.normalize("NFKD", name)
        if not unicodedata.combining(c)
    )
    return " ".join(re.findall(r"[a-z]+", name.lower()))


def place(s):
    return s.str.strip().str.lower().str.replace(r"\s+", " ", regex=True)


def geography(d, gp):
    d = d.copy()
    d["district_key"] = place(d.district_raw)
    d["block_key"] = place(d.samiti_raw).str.replace(
        r" panchayat samiti$", "", regex=True
    )
    d["gp_key"] = place(d[gp])
    return d


def fit(names, labels):
    model = make_pipeline(
        TfidfVectorizer(
            analyzer="char_wb", ngram_range=(2, 5), sublinear_tf=True
        ),
        LogisticRegression(C=10, max_iter=500),
    )
    return model.fit(names, labels.astype(int))


def probabilities(model, names):
    unique = names.dropna().unique()
    return names.map(dict(zip(unique, model.predict_proba(unique)[:, 1])))


def run(release):
    frames = []
    for key, digest in HASHES.items():
        file = release / (key + ".parquet")
        if hashlib.sha256(file.read_bytes()).hexdigest() != digest:
            raise ValueError(f"Unexpected source checksum: {file}")
        frames.append(pd.read_parquet(file))
    candidates, prior, current = frames
    train = candidates.loc[candidates.primary_reserved_woman.eq(0)].copy()
    train["name"] = train.candidate_name.map(latin)
    train = train.loc[
        train.name.str.len().gt(1) & train.candidate_woman.notna()
    ]
    prior = geography(prior, "gram_panchayat")
    current = geography(current, "gp_raw")
    current["reserved_2026"] = current.reserved_raw.str.endswith("(Woman)")
    current["winner_latin"] = current.winner_name.map(latin)
    current["winner_latin_method"] = np.where(
        current.winner_name.str.contains("[ऀ-ॿ]"),
        "indic-transliteration 2.3.82 IAST",
        "source",
    )
    current["name_scored"] = current.winner_latin.str.len().gt(1)
    prior["name"] = prior.winner_name.map(latin)
    check = prior.loc[
        prior.primary_reserved_woman.eq(0)
        & prior.winner_woman_2020.notna()
        & prior.name.str.len().gt(1)
    ].copy()
    first = train.name.str.split().str[0]
    test_first = check.name.str.split().str[0]
    for tr, te in GroupKFold(5).split(train, groups=first):
        model = fit(train.iloc[tr].name, train.iloc[tr].candidate_woman)
        take = test_first.isin(first.iloc[te])
        check.loc[take, "p"] = probabilities(model, check.loc[take, "name"])
    model = fit(train.name, train.candidate_woman)
    unseen = ~test_first.isin(first)
    if unseen.any():
        check.loc[unseen, "p"] = probabilities(
            model, check.loc[unseen, "name"]
        )
    assert check.p.notna().all()
    current["winner_female_probability_from_name"] = probabilities(
        model, current.winner_latin.where(current.name_scored)
    )
    current["winner_female_probability_method"] = (
        "character n-gram logistic, 2020 Rajasthan open-seat candidates"
    )
    keys = ["district_key", "block_key", "gp_key"]
    old = prior.loc[
        ~prior.duplicated(keys, keep=False),
        keys + ["primary_reserved_woman", "winner_woman_2020"],
    ]
    with_matches = current.loc[~current.duplicated(keys, keep=False)].merge(
        old, on=keys, validate="one_to_one"
    )
    panel = current.merge(
        with_matches[
            [
                "source_file",
                "source_row",
                "primary_reserved_woman",
                "winner_woman_2020",
            ]
        ],
        how="left",
        on=["source_file", "source_row"],
        validate="one_to_one",
    )
    # Independently match a block and GP across a renamed district only if the
    # block belongs to one district statewide in each year. Keep strict links.
    portable = ["block_key", "gp_key"]

    def unambiguous_blocks(frame):
        return (
            frame.groupby("block_key").district_key.transform("nunique").eq(1)
        )

    old_extra = prior.loc[
        unambiguous_blocks(prior) & ~prior.duplicated(portable, keep=False),
        portable + ["primary_reserved_woman"],
    ]
    new_extra = current.loc[
        unambiguous_blocks(current) & ~current.duplicated(portable, keep=False)
    ]
    extra = new_extra.merge(old_extra, on=portable, validate="one_to_one")
    panel = panel.merge(
        extra[["source_file", "source_row", "primary_reserved_woman"]].rename(
            columns={"primary_reserved_woman": "prior_district_sensitivity"}
        ),
        how="left",
        on=["source_file", "source_row"],
        validate="one_to_one",
    )
    panel["prior_district_sensitivity"] = (
        panel.primary_reserved_woman.combine_first(
            panel.prior_district_sensitivity
        )
    )
    assert len(panel) == len(current)
    OUT.mkdir(parents=True, exist_ok=True)
    cols = keys + [
        "source_file",
        "source_row",
        "gp_raw",
        "prior_district_sensitivity",
        "reserved_2026",
        "reserved_raw",
        "candidate_count",
        "unopposed",
        "primary_reserved_woman",
        "winner_woman_2020",
        "winner_latin",
        "winner_latin_method",
        "winner_female_probability_method",
        "winner_female_probability_from_name",
    ]
    panel[cols].to_parquet(OUT / "linked_winners.parquet", index=False)
    history = pd.read_parquet(
        ROOT / "data/raj/raj_15_20.parquet",
        columns=[
            "match_key_2020",
            "treat_2015",
            "treat_2020",
            "female_winner_2020",
        ],
    )
    h = history.loc[history.treat_2020.eq(0) & history.treat_2015.notna()]
    h = h.loc[~h.duplicated("match_key_2020", keep=False)]
    comparable = check.loc[~check.duplicated("match_key", keep=False)].merge(
        h,
        left_on="match_key",
        right_on="match_key_2020",
        validate="one_to_one",
    )
    comparable = comparable.loc[
        comparable.female_winner_2020.eq(comparable.winner_woman_2020)
    ]
    comparable.groupby("treat_2015").agg(
        n=("p", "size"),
        predicted=("p", "mean"),
        recorded=("winner_woman_2020", "mean"),
    ).to_csv(OUT / "historical_check.csv")
    calibration = check.groupby(
        pd.cut(check.p, bins=np.linspace(0, 1, 11), include_lowest=True),
        observed=True,
    )
    calibration.agg(
        n=("p", "size"),
        predicted=("p", "mean"),
        observed=("winner_woman_2020", "mean"),
    ).to_csv(OUT / "calibration.csv")
    stats = dict(
        source_commit="9a00724ff69f7f3677427681fc20bd9d7a337e55",
        sha256=HASHES,
        training_open_candidates=len(train),
        validated_open_winners=len(check),
        validation_auc=roc_auc_score(
            check.winner_woman_2020.astype(int), check.p
        ),
        validation_brier=brier_score_loss(
            check.winner_woman_2020.astype(int), check.p
        ),
        validation_predicted_share=check.p.mean(),
        validation_observed_share=float(check.winner_woman_2020.mean()),
        rows_2020=len(prior),
        rows_2026=len(panel),
        matched=len(with_matches),
        scorable=int(current.name_scored.sum()),
        reserved_2026_mean_score=panel.loc[
            panel.reserved_2026, "winner_female_probability_from_name"
        ].mean(),
    )
    (OUT / "MANIFEST.json").write_text(json.dumps(stats, indent=2) + "\n")
    print(json.dumps(stats, indent=2))


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--release", type=Path, default=RELEASE)
    run(parser.parse_args().release)
