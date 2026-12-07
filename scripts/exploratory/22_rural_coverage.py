# /// script
# requires-python = ">=3.11"
# dependencies = ["pandas==2.3.3", "pyarrow==23.0.1", "PyYAML==6.0.3"]
# ///
"""Audit GP-head records and published links in pinned local_elections.

Election rows count individual office records. Transition rows count published
links whose endpoints survive the election filters. Seats without a recorded
women's quota include caste-reserved seats. Haryana
restricted those seats to men in 2022. Outcome counts describe available
fields; each state's documentation determines their appropriate analytical use.
For Haryana elections through 2016, each arm mean averages name scores.
State-specific supplementary panels (including UP links) are outside this
national seat-link table. Maharashtra candidate pairs are exact place-name
matches between ordinary election reports. Even after checking other observed
events, continuity requires separate geographic and mandate records.
"""

import subprocess
from pathlib import Path

import pandas as pd
import pyarrow.parquet as pq
import yaml

ROOT = Path(__file__).resolve().parents[2]
OUTPUT = ROOT / "data/results/rural_coverage.csv"


def git(repo, *args):
    return subprocess.check_output(
        ["git", "-C", repo, *args], text=True
    ).strip()


def maharashtra_candidates(repo, ref):
    """Summarize the state review and count measured open offices."""

    def read_supplement(name):
        rel = f"data/maharashtra/release/{name}.parquet"
        if git(repo, "hash-object", str(repo / rel)) != git(
            repo, "rev-parse", f"{ref}:{rel}"
        ):
            raise ValueError(f"{rel} differs from the national pin")
        return pd.read_parquet(repo / rel)

    seats = read_supplement("sarpanch_results").set_index(
        "seat_event_id", verify_integrity=True
    )
    links = read_supplement("gp_link_candidates")
    rows = []
    for (a, b), group in links.groupby(["from_year", "to_year"]):
        counts = group.disposition.value_counts()
        kept = group[group.disposition.eq("candidate")]
        # Only candidate rows have a unique usable endpoint in each year.
        prior = seats.loc[kept.from_event_ids].reset_index(drop=True)
        later = seats.loc[kept.to_event_ids].reset_index(drop=True)
        if not (prior.year.eq(a).all() and later.year.eq(b).all()):
            raise ValueError("Wrong year in Maharashtra candidate links")
        scored = prior[
            later.reserved_woman.eq(0)
            & later.winner_woman_from_candidates.notna()
        ]
        by_elections = group.intervening_by_election_ids.ne("").sum()
        rows.append(
            dict(
                record="candidate_links",
                state="maharashtra",
                from_year=a,
                to_year=b,
                state_source="local_elections_maharashtra",
                exact_name_pairs=len(group),
                ambiguous_endpoint_pairs=counts.get("ambiguous_endpoint", 0),
                conflicting_quota_pairs=counts.get("conflicting_quota", 0),
                intervening_event_pairs=counts.get("intervening_event", 0),
                intervening_general_pairs=group.intervening_general_ids.ne(
                    ""
                ).sum(),
                intervening_by_election_pairs=by_elections,
                unresolved_event_order_pairs=counts.get(
                    "unresolved_event_order", 0
                ),
                pairs_without_observed_interruption=len(kept),
                prior_reserved_sex_field=scored.reserved_woman.eq(1).sum(),
                prior_open_sex_field=scored.reserved_woman.eq(0).sum(),
            )
        )
    return rows


def main():
    source = yaml.safe_load((ROOT / "data/manifest.yaml").read_text())[
        "upstream"
    ]
    national = source["local_elections"]
    repo = ROOT / national["sibling"]
    tree = git(repo, "ls-tree", "-r", national["ref"], "data/master")
    files = {}
    for line in tree.splitlines():
        obj, name = line.split("\t")
        files[name] = obj.split()[-1]

    def read(name, columns=None, filters=None):
        rel = f"data/master/{name}.parquet"
        path = repo / rel
        if git(repo, "hash-object", str(path)) != files[rel]:
            raise ValueError(
                f"{path} differs from the pinned national release"
            )
        return pq.read_table(
            path, columns=columns, filters=filters
        ).to_pandas()

    states = [
        Path(file).stem.removeprefix("master_")
        for file in files
        if Path(file).match("master_*.parquet") and "extras" not in file
    ]
    tier = [("tier", "=", "gp_head")]
    columns = [
        "year",
        "row_id",
        "election_type",
        "reserved_woman",
        "quality_flags",
        "winner",
        "source_repo",
    ]
    frames = []
    rows = []
    for state in states:
        frame = read(f"master_{state}", columns, tier)
        if frame.empty:
            rows.append(dict(record="no_gp_head", state=state, gp_head_rows=0))
            continue
        frame = frame.astype(
            {
                "election_type": "string",
                "quality_flags": "string",
                "winner": "string",
                "reserved_woman": "Int64",
            }
        )
        frame["state"] = state
        frames.append(frame)
    heads = pd.concat(frames, ignore_index=True).set_index(
        "row_id", verify_integrity=True
    )
    outcome_cols = ["winner_woman", "winner_woman_probability"]
    extras = read("master_extras", filters=[("column", "in", outcome_cols)])
    extras = extras[extras.row_id.isin(heads.index)].pivot(
        index="row_id", columns="column", values="value"
    )
    heads = heads.join(extras[outcome_cols].apply(pd.to_numeric))
    if not heads.winner_woman.dropna().isin([0, 1]).all():
        raise ValueError("Unexpected values for winner sex")
    if not heads.winner_woman_probability.dropna().between(0, 1).all():
        raise ValueError("Name probabilities outside [0, 1]")
    flags = heads.quality_flags.astype("string").fillna("")
    uncertain = flags.str.contains(
        "gender_not_stated|reservation_source_conflict"
    )
    heads["quota"] = heads.reserved_woman.mask(uncertain)
    by = (
        heads.election_type.astype("string")
        .str.lower()
        .eq("by election")
        .fillna(False)
    )
    ordinary = heads.loc[~by]
    for (state, year), g in heads.groupby(["state", "year"], observed=True):
        main = g.loc[~by.loc[g.index]]
        rows.append(
            dict(
                record="election",
                state=state,
                to_year=year,
                state_source="|".join(sorted(g.source_repo.dropna().unique())),
                gp_head_rows=len(main),
                by_election_rows=len(g) - len(main),
                known_reservations=main.quota.count(),
                named_winners=main.winner.count(),
                winner_sex_field=main.winner_woman.count(),
                winner_name_probability=main.winner_woman_probability.count(),
            )
        )

    links = read("supplemental_seat_links", filters=tier)
    links = links.astype({"from_year": int, "to_year": int})
    for (state, a, b), pair in links.groupby(
        ["state", "from_year", "to_year"], observed=True
    ):
        slug = state.lower().replace(" ", "_")
        ends = []
        for side, year in [("from", a), ("to", b)]:
            ids = pair[f"{side}_row_id"]
            if ids.duplicated().any() or not ids.isin(heads.index).all():
                raise ValueError(
                    f"Duplicate or missing endpoint: {state} {a}-{b}"
                )
            end = heads.loc[ids]
            if not (end.year.eq(year) & end.state.eq(slug)).all():
                raise ValueError(f"Wrong state or year: {state} {a}-{b}")
            ends.append(end.rename_axis("row_id").reset_index())
        prior, later = ends
        valid = (
            prior.row_id.isin(ordinary.index)
            & later.row_id.isin(ordinary.index)
            & later.quota.eq(0)
        )
        row = dict(
            record="transition",
            state=slug,
            from_year=a,
            to_year=b,
            published_links=len(pair),
        )
        for value, arm in [(1, "prior_reserved"), (0, "prior_open")]:
            group = later[valid & prior.quota.eq(value)]
            row[f"{arm}_later_without_womens_quota"] = len(group)
            row[f"{arm}_sex_field"] = group.winner_woman.count()
            score = group.winner_woman_probability
            row[f"{arm}_name_scores"] = score.count()
            if slug == "haryana" and b in (2005, 2010, 2016):
                row[f"{arm}_mean_name_score"] = score.mean()
        rows.append(row)
    rows.extend(maharashtra_candidates(repo, national["ref"]))
    result = pd.DataFrame(rows).sort_values(["state", "to_year", "record"])
    for column in result.select_dtypes("number"):
        if "mean" not in column:
            result[column] = result[column].astype("Int64")
    result.to_csv(OUTPUT, index=False, float_format="%.6f")


if __name__ == "__main__":
    main()
