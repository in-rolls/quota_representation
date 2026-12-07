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
RELEASE = ROOT.parent / "local_elections/data/master"
HASHES = {
    "master_rajasthan": (
        "ccedaeccad81bc3da2b137e2f7542d05" "9f11c3d51b6b808d08bc09c44b33047e"
    ),
    "candidates_rajasthan": (
        "fdcd416c4e7ea24a9f5504e387a91fa6" "92f05ac8f9e7a5b6a359c1a793899381"
    ),
    "master_extras": (
        "4d1ce248c796ee2b17929e740c7146de" "f2022dbea94d6a9de38ae25b342c8cc5"
    ),
    "supplemental_seat_links": (
        "e1a4543fc894f51bc4170f50dc673a1c" "9bbfd02fc6f6b20f20b7ca808df110cc"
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
    for name, digest in HASHES.items():
        file = release / (name + ".parquet")
        with file.open("rb") as stream:
            if hashlib.file_digest(stream, "sha256").hexdigest() != digest:
                raise ValueError(f"Unexpected pooled input checksum: {file}")
    seats = pd.read_parquet(
        release / "master_rajasthan.parquet",
        filters=[("tier", "=", "gp_head")],
    )
    candidates = pd.read_parquet(
        release / "candidates_rajasthan.parquet",
        filters=[
            ("tier", "=", "gp_head"),
            ("year", "=", 2020),
            ("election_type", "=", "General Election"),
        ],
    )
    extra = pd.read_parquet(
        release / "master_extras.parquet",
        filters=[
            ("column", "in", ["winner_woman", "total_candidates_stated"])
        ],
    )
    extra = extra[extra.row_id.isin(seats.row_id)].pivot(
        index="row_id", columns="column", values="value"
    )
    seats = seats.join(
        extra.apply(pd.to_numeric), on="row_id", validate="one_to_one"
    )
    prior = seats.loc[
        seats.year.eq(2020) & seats.election_type.eq("General Election")
    ].copy()
    current = seats.loc[seats.year.eq(2026)].copy()
    links = pd.read_parquet(
        release / "supplemental_seat_links.parquet",
        filters=[("state", "=", "Rajasthan"), ("tier", "=", "gp_head")],
    )
    train = candidates.loc[candidates.reserved_woman.eq(0)].copy()
    train["name"] = train.candidate_name.map(latin)
    train = train.loc[
        train.name.str.len().gt(1) & train.candidate_woman.notna()
    ]
    assert current.reserved_woman.isin([0, 1]).all()
    current["reserved_2026"] = current.reserved_woman.eq(1)
    current["district_key"] = place(current.district)
    current["block_key"] = place(current.block)
    current["gp_key"] = place(current.gram_panchayat)
    current["candidate_count"] = current.total_candidates_stated
    current["winner_latin"] = current.winner.map(latin)
    current["winner_latin_method"] = np.where(
        current.winner.str.contains("[ऀ-ॿ]"),
        "indic-transliteration 2.3.82 IAST",
        "source",
    )
    current["name_scored"] = current.winner_latin.str.len().gt(1)
    prior["name"] = prior.winner.map(latin)
    check = prior.loc[
        prior.reserved_woman.eq(0)
        & prior.winner_woman.notna()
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
    pairs = links.loc[
        links.from_year.eq("2020") & links.to_year.eq("2026"),
        ["from_row_id", "to_row_id", "link_pass"],
    ]
    history = prior[["row_id", "reserved_woman", "district", "block"]].rename(
        columns={
            "row_id": "from_row_id",
            "reserved_woman": "primary_reserved_woman",
            "district": "prior_district",
            "block": "prior_block",
        }
    )
    history = pairs.merge(history, on="from_row_id", validate="one_to_one")
    panel = current.merge(
        history,
        left_on="row_id",
        right_on="to_row_id",
        how="left",
        validate="one_to_one",
    )
    assert len(history) == len(pairs) == panel.from_row_id.notna().sum()
    panel["same_geography"] = (
        place(panel.district).eq(place(panel.prior_district))
        & place(panel.block).eq(place(panel.prior_block))
    ).fillna(False)
    cols = [
        "row_id",
        "from_row_id",
        "link_pass",
        "same_geography",
        "district_key",
        "block_key",
        "gp_key",
        "reserved_2026",
        "candidate_count",
        "unopposed",
        "primary_reserved_woman",
        "winner_latin",
        "winner_latin_method",
        "winner_female_probability_method",
        "winner_female_probability_from_name",
    ]
    OUT.mkdir(parents=True, exist_ok=True)
    panel[cols].to_parquet(OUT / "linked_winners.parquet", index=False)
    previous = links.loc[links.from_year.eq("2015") & links.to_year.eq("2020")]
    history_2015 = seats.loc[
        seats.year.eq(2015), ["row_id", "reserved_woman"]
    ].rename(columns={"row_id": "from_row_id", "reserved_woman": "treat_2015"})
    comparable = check.merge(
        previous, left_on="row_id", right_on="to_row_id", validate="one_to_one"
    ).merge(history_2015, on="from_row_id", validate="one_to_one")
    comparable.groupby("treat_2015").agg(
        n=("p", "size"),
        predicted=("p", "mean"),
        recorded=("winner_woman", "mean"),
    ).to_csv(OUT / "historical_check.csv")
    calibration = check.groupby(
        pd.cut(check.p, bins=np.linspace(0, 1, 11), include_lowest=True),
        observed=True,
    )
    calibration.agg(
        n=("p", "size"),
        predicted=("p", "mean"),
        observed=("winner_woman", "mean"),
    ).to_csv(OUT / "calibration.csv")
    stats = dict(
        source_repository="in-rolls/local_elections",
        sha256=HASHES,
        training_open_candidates=len(train),
        validated_open_winners=len(check),
        validation_auc=roc_auc_score(check.winner_woman.astype(int), check.p),
        validation_brier=brier_score_loss(
            check.winner_woman.astype(int), check.p
        ),
        validation_predicted_share=check.p.mean(),
        validation_observed_share=float(check.winner_woman.mean()),
        rows_2020=len(prior),
        rows_2026=len(panel),
        matched=len(pairs),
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
