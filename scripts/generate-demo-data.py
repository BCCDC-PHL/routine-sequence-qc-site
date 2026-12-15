#!/usr/bin/env python3
"""
Generate a demo dataset for the Routine Sequence QC site.

The files have the same names and shapes as those written by
routine-sequence-qc-collector, so the site can be run (locally, or as a
public demo on GitHub Pages) without access to real data. Everything is
made up: run IDs, library IDs, projects, metrics and QC thresholds.

Output layout (under --output-dir):

    data/runs.json
    data/demo.json                               (marks the data as a demo)
    data/library-qc/<run_id>_library_qc.json
    data/species-abundance/<run_id>_species_abundance.json
    data/bracken-species-abundances/<run_id>/<library_id>_bracken_species_abundances.tsv
    data/multiqc/<run_id>_multiqc.html          (placeholder page)
    data/fastqc/<run_id>/<library_id>_R{1,2}_fastqc.html  (placeholder pages)

The output is deterministic for a given --seed, so the demo looks the
same every time it is rebuilt. Uses only the Python standard library.
"""

import argparse
import csv
import datetime
import html
import json
import os
import random
import shutil

# Species seen in the demo, with genome sizes (Mb) and NCBI taxonomy IDs.
SPECIES = {
    "Salmonella enterica": {"genome_size_mb": 4.8, "taxid": 28901},
    "Escherichia coli": {"genome_size_mb": 5.1, "taxid": 562},
    "Mycobacterium tuberculosis": {"genome_size_mb": 4.4, "taxid": 1773},
    "Klebsiella pneumoniae": {"genome_size_mb": 5.5, "taxid": 573},
    "Staphylococcus aureus": {"genome_size_mb": 2.8, "taxid": 1280},
    "Neisseria gonorrhoeae": {"genome_size_mb": 2.2, "taxid": 485},
    "Streptococcus pneumoniae": {"genome_size_mb": 2.1, "taxid": 1313},
    "Listeria monocytogenes": {"genome_size_mb": 2.9, "taxid": 1639},
    "Legionella pneumophila": {"genome_size_mb": 3.4, "taxid": 446},
}

# Low-level contaminants and other species that show up below the top hit.
# Homo sapiens is never chosen as the inferred species (as in the collector).
BACKGROUND_SPECIES = {
    "Homo sapiens": 9606,
    "Cutibacterium acnes": 1747,
    "Escherichia phage phiX174": 10847,
    "Ralstonia pickettii": 329,
    "Enterobacter cloacae": 550,
    "Citrobacter freundii": 546,
}

# Demo projects: samplesheet project ID -> (translated project ID or None,
# the species sequenced in that project: one name, a list to pick from, or
# None for any species).
PROJECTS = {
    "salmonella_surveillance": ("SAL-SURV", "Salmonella enterica"),
    "ecoli_surveillance": ("STEC-SURV", "Escherichia coli"),
    "tb_genomics": ("TB-GEN", "Mycobacterium tuberculosis"),
    "amr_carbapenemase": ("CPO", ["Klebsiella pneumoniae", "Escherichia coli"]),
    "gonorrhoea_amr": (None, "Neisseria gonorrhoeae"),
    "outbreak_response": (None, None),
}

# Run-level QC checks, applied the way the pipeline applies them.
# Thresholds are invented for the demo and differ by instrument.
RUN_QC_THRESHOLDS = {
    "miseq": {
        "ErrorRate": (2.0, "below"),
        "PercentPf": (70.0, "above"),
        "PercentGtQ30": (70.0, "above"),
        "PercentAligned": (0.5, "above"),
        "YieldTotal": (1.0, "above"),
        "SumSampleFastqFileSizesMb": (500.0, "above"),
    },
    "nextseq": {
        "ErrorRate": (1.5, "below"),
        "PercentPf": (65.0, "above"),
        "PercentGtQ30": (75.0, "above"),
        "PercentAligned": (0.5, "above"),
        "YieldTotal": (10.0, "above"),
        "SumSampleFastqFileSizesMb": (5000.0, "above"),
    },
    "i100": {
        "ErrorRate": (1.5, "below"),
        "PercentPf": (70.0, "above"),
        "PercentGtQ30": (80.0, "above"),
        "PercentAligned": (0.5, "above"),
        "YieldTotal": (3.0, "above"),
        "SumSampleFastqFileSizesMb": (1500.0, "above"),
    },
}

# Libraries per run, by instrument.
LIBRARIES_PER_RUN = {"miseq": (8, 16), "nextseq": (24, 40), "i100": (12, 24)}

# Roughly how many bases (per library) each instrument produces.
BASES_PER_LIBRARY = {"miseq": 2.5e8, "nextseq": 6.0e8, "i100": 4.5e8}

# Gzipped FASTQ is roughly this many bytes per base.
FASTQ_BYTES_PER_BASE = 0.55

# One placeholder library per run is a negative control (no-template
# control) with almost no reads and no inferred species.
NEGATIVE_CONTROL_PROJECT = "controls"


def run_dates(start, end, n, rng):
    """`n` distinct, sorted dates spread between `start` and `end`."""
    span = (end - start).days
    days = sorted(rng.sample(range(span + 1), n))
    return [start + datetime.timedelta(days=d) for d in days]


def instrument_for(date, rng):
    """Which instrument ran on `date`: MiSeq early on, NextSeq added in
    2022, and the i100 replacing the MiSeq from 2025."""
    if date.year < 2022:
        return "miseq"
    if date.year < 2025:
        return rng.choice(["miseq", "miseq", "nextseq"])
    return rng.choice(["i100", "i100", "nextseq"])


def alnum(rng, n, alphabet="ABCDEFGHJKLMNPQRSTUVWXYZ0123456789"):
    return "".join(rng.choice(alphabet) for _ in range(n))


def make_run_id(date, instrument_type, run_number, rng):
    """A run ID matching the collector's regex for `instrument_type`."""
    if instrument_type == "miseq":
        # \d{6}_M\d{5}_\d+_\d{9}-[A-Z0-9]{5}
        return f"{date:%y%m%d}_M00999_{run_number:04d}_000000000-{alnum(rng, 5)}"
    if instrument_type == "nextseq":
        # \d{6}_VH\d{5}_\d+_[A-Z0-9]{9}
        return f"{date:%y%m%d}_VH00999_{run_number}_AA{alnum(rng, 7)}"
    # \d{8}_SH\d{5}_\d+_[A-Z0-9]{10}-[A-Z0-9]{3}
    return f"{date:%Y%m%d}_SH00999_{run_number:04d}_ASC{alnum(rng, 7, '0123456789')}-SC{rng.randint(1, 9)}"


def species_abundances(rng, main_species):
    """Top-5 species abundances for a library, as (name, fraction) pairs,
    most abundant first. `main_species` None means a negative control."""
    if main_species is None:
        names = rng.sample(list(BACKGROUND_SPECIES), 5)
        fractions = sorted((rng.uniform(0.01, 0.2) for _ in range(5)), reverse=True)
        return list(zip(names, fractions))

    main_fraction = rng.uniform(0.80, 0.99)
    # Occasionally a sample is mostly human reads, or mixed with a second
    # organism, which is what the inferred species logic has to handle.
    pairs = [(main_species, main_fraction)]
    remaining = 1.0 - main_fraction
    others = [s for s in list(SPECIES) + list(BACKGROUND_SPECIES) if s != main_species]
    for name in rng.sample(others, 4):
        f = rng.uniform(0, remaining * 0.6)
        pairs.append((name, f))
        remaining -= f
    return sorted(pairs, key=lambda p: p[1], reverse=True)


def infer_species(abundances):
    """The most abundant non-human species, as the collector infers it."""
    for name, fraction in abundances:
        if name != "Homo sapiens" and name in SPECIES:
            return name, fraction
    return None, None


def make_libraries(run_id, instrument_type, date, rng, quality):
    """Library QC and species abundance records for one run.

    `quality` scales Q30 and yield, so a poor run has poor libraries too."""
    lo, hi = LIBRARIES_PER_RUN[instrument_type]
    n = rng.randint(lo, hi)
    library_qc = []
    species_abundance = []
    bracken = {}

    for i in range(n):
        is_control = i == n - 1
        if is_control:
            library_id = f"NTC-{date:%y%m%d}"
            samplesheet_project_id = NEGATIVE_CONTROL_PROJECT
            translated = None
            main_species = None
        else:
            library_id = f"DEMO{date:%y}-{rng.randint(10000, 99999)}"
            samplesheet_project_id = rng.choice(list(PROJECTS))
            translated, project_species = PROJECTS[samplesheet_project_id]
            if isinstance(project_species, list):
                main_species = rng.choice(project_species)
            else:
                main_species = project_species or rng.choice(list(SPECIES))
        project_id = translated or samplesheet_project_id

        abundances = species_abundances(rng, main_species)

        sa = {"library_id": library_id, "project_id": project_id}
        for k, (name, fraction) in enumerate(abundances, start=1):
            sa[f"abundance_{k}_name"] = name
            sa[f"abundance_{k}_fraction_total_reads"] = round(fraction, 5)
        species_abundance.append(sa)
        bracken[library_id] = abundances

        lib = {
            "library_id": library_id,
            "samplesheet_project_id": samplesheet_project_id,
        }
        if translated:
            lib["translated_project_id"] = translated
        lib["project_id"] = project_id

        if is_control:
            total_bases = rng.randint(5_000, 400_000)
        else:
            total_bases = int(BASES_PER_LIBRARY[instrument_type] * quality * rng.uniform(0.3, 1.8))

        inferred, fraction = infer_species(abundances)
        if inferred is not None:
            lib["inferred_species_name"] = inferred
            lib["inferred_species_percent"] = round(100 * fraction, 3)
            genome_size_mb = SPECIES[inferred]["genome_size_mb"]
            lib["inferred_species_genome_size_mb"] = genome_size_mb
        lib["total_bases"] = total_bases
        if inferred is not None:
            lib["inferred_species_estimated_depth"] = (
                total_bases * fraction / (genome_size_mb * 1_000_000)
            )
        lib["percent_bases_above_q30"] = round(
            min(99.0, rng.uniform(80, 96) * quality), 3
        )
        library_qc.append(lib)

    return library_qc, species_abundance, bracken


def check_metric(metric, value, threshold, above_or_below):
    passed = value > threshold if above_or_below == "above" else value < threshold
    return {
        "metric": metric,
        "threshold": threshold,
        "pass_above_or_below": above_or_below,
        "value": value,
        "pass_fail": "PASS" if passed else "FAIL",
    }


def run_qc_check(instrument_type, library_qc, rng, quality, fail_metric=None):
    """The run-level QC check for a run, in the shape the collector copies
    into runs.json. `fail_metric` forces that one metric below threshold."""
    thresholds = RUN_QC_THRESHOLDS[instrument_type]
    total_bases = sum(lib["total_bases"] for lib in library_qc)
    values = {
        "ErrorRate": round(rng.uniform(0.2, 1.1) / quality, 2),
        "PercentPf": round(min(99.0, rng.uniform(75, 95) * quality), 2),
        "PercentGtQ30": round(min(99.0, rng.uniform(80, 95) * quality), 2),
        "PercentAligned": round(rng.uniform(0.8, 6.0), 2),
        "YieldTotal": round(total_bases / 1e9 * rng.uniform(1.05, 1.2), 2),
        "SumSampleFastqFileSizesMb": round(total_bases * FASTQ_BYTES_PER_BASE / 1e6, 1),
    }
    if fail_metric is not None:
        threshold, above_or_below = thresholds[fail_metric]
        factor = 0.8 if above_or_below == "above" else 1.25
        values[fail_metric] = round(threshold * factor, 2)

    checked = [
        check_metric(metric, values[metric], *thresholds[metric])
        for metric in thresholds
    ]
    overall = "FAIL" if any(c["pass_fail"] == "FAIL" for c in checked) else "PASS"
    return {"checked_metrics": checked, "overall_qc_pass_fail": overall}


PLACEHOLDER_PAGE = """<!DOCTYPE html>
<html>
  <head>
    <meta charset="UTF-8">
    <title>{title}</title>
    <style>
      body {{ font-family: Arial, sans-serif; margin: 3em auto; max-width: 40em; color: #333; }}
      h1 {{ color: #004a87; font-size: 1.4em; }}
      code {{ background: #f2f2f2; padding: 0 0.25em; }}
    </style>
  </head>
  <body>
    <h1>{title}</h1>
    <p>This is a placeholder in the demo dataset. On a real deployment, this
    link opens the {report} report produced by the routine sequence QC
    pipeline for <code>{subject}</code>.</p>
  </body>
</html>
"""


def write_placeholder(path, title, report, subject):
    with open(path, "w") as f:
        f.write(PLACEHOLDER_PAGE.format(
            title=html.escape(title), report=report, subject=html.escape(subject)
        ))


def write_bracken_tsv(path, abundances, total_reads):
    """A Bracken species abundance table, in the columns Bracken writes."""
    with open(path, "w", newline="") as f:
        writer = csv.writer(f, delimiter="\t", lineterminator="\n")
        writer.writerow([
            "name", "taxonomy_id", "taxonomy_lvl", "kraken_assigned_reads",
            "added_reads", "new_est_reads", "fraction_total_reads",
        ])
        for name, fraction in abundances:
            taxid = SPECIES.get(name, {}).get("taxid") or BACKGROUND_SPECIES.get(name)
            est = int(total_reads * fraction)
            assigned = int(est * 0.9)
            writer.writerow([name, taxid, "S", assigned, est - assigned, est, f"{fraction:.5f}"])


def write_json(path, data):
    with open(path, "w") as f:
        json.dump(data, f, indent=2)
        f.write("\n")


def generate(output_dir, num_runs, seed, start, end):
    rng = random.Random(seed)
    data_dir = os.path.join(output_dir, "data")
    if os.path.exists(data_dir):
        shutil.rmtree(data_dir)
    for sub in ["library-qc", "species-abundance", "bracken-species-abundances", "multiqc", "fastqc"]:
        os.makedirs(os.path.join(data_dir, sub))

    dates = run_dates(start, end, num_runs, rng)
    run_numbers = {"miseq": 600, "nextseq": 100, "i100": 1}

    # A few runs get specific stories, so the demo shows each state the
    # site has to handle. Indices count from the oldest run.
    no_qc_check = {0, 1, 2}           # Collected before run QC checks existed.
    poor_run = {num_runs // 3}        # Bad all round: several metrics fail.
    single_failure = {                # Fine apart from one metric.
        num_runs // 2: "PercentAligned",
        num_runs - 4: "SumSampleFastqFileSizesMb",
    }

    runs = []
    for i, date in enumerate(dates):
        instrument_type = instrument_for(date, rng)
        run_numbers[instrument_type] += rng.randint(3, 12)
        run_id = make_run_id(date, instrument_type, run_numbers[instrument_type], rng)
        quality = 0.72 if i in poor_run else rng.uniform(0.97, 1.03)

        library_qc, species_abundance, bracken = make_libraries(
            run_id, instrument_type, date, rng, quality
        )

        if i in no_qc_check:
            qc_check = {"checked_metrics": [], "overall_qc_pass_fail": None}
        else:
            qc_check = run_qc_check(
                instrument_type, library_qc, rng, quality, single_failure.get(i)
            )

        runs.append({
            "run_id": run_id,
            "instrument_type": instrument_type,
            "run_qc_check": qc_check,
        })

        write_json(os.path.join(data_dir, "library-qc", f"{run_id}_library_qc.json"), library_qc)
        write_json(os.path.join(data_dir, "species-abundance", f"{run_id}_species_abundance.json"), species_abundance)
        write_placeholder(
            os.path.join(data_dir, "multiqc", f"{run_id}_multiqc.html"),
            f"MultiQC report: {run_id}", "MultiQC", run_id,
        )

        bracken_dir = os.path.join(data_dir, "bracken-species-abundances", run_id)
        fastqc_dir = os.path.join(data_dir, "fastqc", run_id)
        os.makedirs(bracken_dir)
        os.makedirs(fastqc_dir)
        for lib in library_qc:
            library_id = lib["library_id"]
            # 2 x 150 bp reads, near enough.
            total_reads = max(1, lib["total_bases"] // 150)
            write_bracken_tsv(
                os.path.join(bracken_dir, f"{library_id}_bracken_species_abundances.tsv"),
                bracken[library_id], total_reads,
            )
            for read in ["R1", "R2"]:
                write_placeholder(
                    os.path.join(fastqc_dir, f"{library_id}_{read}_fastqc.html"),
                    f"FastQC report: {library_id} {read}", "FastQC", f"{run_id} / {library_id} {read}",
                )

    # The collector lists runs in run ID order.
    runs.sort(key=lambda r: r["run_id"])
    write_json(os.path.join(data_dir, "runs.json"), runs)

    # Not written by the collector: the site shows this message so that
    # nobody mistakes the demo for real data.
    write_json(os.path.join(data_dir, "demo.json"), {
        "message": "Demo site: all runs, libraries and QC results shown here are made up.",
    })
    return runs


def parse_date(s):
    return datetime.date.fromisoformat(s)


def main():
    parser = argparse.ArgumentParser(description=__doc__.split("\n\n")[1])
    parser.add_argument("-o", "--output-dir", default="target/demo",
                        help="Write the dataset to OUTPUT_DIR/data (replacing anything there). Default: %(default)s")
    parser.add_argument("-n", "--num-runs", type=int, default=40, help="Default: %(default)s")
    parser.add_argument("--seed", type=int, default=20261214, help="Default: %(default)s")
    parser.add_argument("--start", type=parse_date, default=datetime.date(2021, 3, 1),
                        help="Earliest run date, YYYY-MM-DD. Default: %(default)s")
    parser.add_argument("--end", type=parse_date, default=datetime.date(2026, 12, 1),
                        help="Latest run date, YYYY-MM-DD. Default: %(default)s")
    args = parser.parse_args()
    if args.num_runs < 10:
        parser.error("--num-runs must be at least 10, so every demo case has a run")

    runs = generate(args.output_dir, args.num_runs, args.seed, args.start, args.end)
    statuses = {}
    for run in runs:
        s = run["run_qc_check"]["overall_qc_pass_fail"] or "no QC check"
        statuses[s] = statuses.get(s, 0) + 1
    print(f"Wrote {len(runs)} runs to {os.path.join(args.output_dir, 'data')}: {statuses}")


if __name__ == "__main__":
    main()
