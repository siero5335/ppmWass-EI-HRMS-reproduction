#!/usr/bin/env python3

import csv
from collections import defaultdict

RECETOX_CSV    = "output/recetox_inchikeys.csv"
DERIV_CSV      = "output/recetox_derivatives_stripped.csv"
DERIV_ORIG_CSV = "output/recetox_derivatives.csv"
COMBINE_MSP    = "combine_ei.msp"
OUTPUT_MSP     = "output/combine_ei_matched_v3.msp"
MATCHING_LOG   = "output/matching_log_v3.csv"

def load_all_targets():
    targets = {}

    with open(RECETOX_CSV, "r") as f:
        for row in csv.DictReader(f):
            ik14 = row["inchikey_14"].strip()
            if len(ik14) >= 14:
                targets[ik14] = "non_derivative"

    with open(DERIV_CSV, "r") as f:
        for row in csv.DictReader(f):
            if row["status"] == "ok" and row["parent_inchikey14"]:
                ik14 = row["parent_inchikey14"].strip()
                if ik14 not in targets:
                    targets[ik14] = "tms_stripped"

    with open(DERIV_ORIG_CSV, "r") as f:
        for row in csv.DictReader(f):
            ik = row["inchikey"].strip()
            if len(ik) >= 14:
                ik14 = ik[:14]
                if ik14 not in targets:
                    targets[ik14] = "derivative_direct"

    return targets

def main():
    targets = load_all_targets()
    by_source = defaultdict(int)
    for v in targets.values():
        by_source[v] += 1
    print(f"Target InChIKey14: {len(targets)}")
    for s, c in sorted(by_source.items()):
        print(f"  {s}: {c}")

    matched_count = 0
    total_entries = 0
    match_per_ik14 = defaultdict(int)

    print(f"\nStreaming {COMBINE_MSP} ...")
    with open(COMBINE_MSP, "r") as fin, open(OUTPUT_MSP, "w") as fout:
        current_lines = []
        for line in fin:
            if line.strip() == "":
                if current_lines:
                    total_entries += 1
                    ik14 = None
                    for l in current_lines:
                        if l.strip().lower().startswith("inchikey:"):
                            val = l.split(":", 1)[1].strip()
                            if len(val) >= 14:
                                ik14 = val[:14]
                            break
                    if ik14 and ik14 in targets:
                        matched_count += 1
                        match_per_ik14[ik14] += 1
                        for l in current_lines:
                            fout.write(l)
                        fout.write("\n")
                    if total_entries % 100000 == 0:
                        print(f"  {total_entries:,} processed, {matched_count:,} matched")
                current_lines = []
            else:
                current_lines.append(line)

        if current_lines:
            total_entries += 1
            ik14 = None
            for l in current_lines:
                if l.strip().lower().startswith("inchikey:"):
                    val = l.split(":", 1)[1].strip()
                    if len(val) >= 14:
                        ik14 = val[:14]
                    break
            if ik14 and ik14 in targets:
                matched_count += 1
                match_per_ik14[ik14] += 1
                for l in current_lines:
                    fout.write(l)
                fout.write("\n")

    print(f"\nTotal: {total_entries:,}")
    print(f"Matched entries: {matched_count:,}")
    print(f"Matched unique IK14: {len(match_per_ik14)}")

    # Breakdown by source
    for source in ["non_derivative", "tms_stripped", "derivative_direct"]:
        iks = [ik for ik, s in targets.items() if s == source]
        matched_iks = [ik for ik in iks if ik in match_per_ik14]
        spectra = sum(match_per_ik14[ik] for ik in matched_iks)
        print(f"  {source}: {len(matched_iks)}/{len(iks)} compounds, {spectra:,} spectra")

    # Write log
    with open(MATCHING_LOG, "w", newline="") as f:
        writer = csv.writer(f)
        writer.writerow(["inchikey_14", "source", "nist_wiley_count", "matched"])
        for ik14 in sorted(targets.keys()):
            count = match_per_ik14.get(ik14, 0)
            writer.writerow([ik14, targets[ik14], count, "yes" if count > 0 else "no"])

    counts = list(match_per_ik14.values())
    print(f"\nSpectra per compound: min={min(counts)}, median={sorted(counts)[len(counts)//2]}, "
          f"mean={sum(counts)/len(counts):.1f}, max={max(counts)}")

    print(f"\n=== v1 → v3 Comparison ===")
    print(f"  v1: 346 compounds, 2,346 spectra (non-derivative only)")
    print(f"  v3: {len(match_per_ik14)} compounds, {matched_count:,} spectra (all 3 sources)")

if __name__ == "__main__":
    main()
