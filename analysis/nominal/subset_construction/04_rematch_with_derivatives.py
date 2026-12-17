#!/usr/bin/env python3

import csv
from collections import defaultdict

RECETOX_CSV    = "output/recetox_inchikeys.csv"
DERIV_CSV      = "output/recetox_derivatives_stripped.csv"
COMBINE_MSP    = "combine_ei.msp"
OUTPUT_MSP     = "output/combine_ei_matched_v2.msp"
MATCHING_LOG   = "output/matching_log_v2.csv"

def load_all_target_inchikeys():
    targets = {}  # ik14 -> source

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

    return targets

def main():
    print("Loading combined InChIKey14 targets...")
    targets = load_all_target_inchikeys()
    n_orig = sum(1 for v in targets.values() if v == "non_derivative")
    n_new  = sum(1 for v in targets.values() if v == "tms_stripped")
    print(f"  Non-derivative: {n_orig}")
    print(f"  TMS-stripped (new): {n_new}")
    print(f"  Total: {len(targets)}")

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
                        print(f"  Processed {total_entries:,}, matched {matched_count:,}")

                current_lines = []
            else:
                current_lines.append(line)

        # Last entry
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

    print(f"\nTotal entries: {total_entries:,}")
    print(f"Matched entries: {matched_count:,}")
    print(f"Matched unique IK14: {len(match_per_ik14)}")

    # Breakdown
    matched_orig = sum(1 for ik in match_per_ik14 if targets.get(ik) == "non_derivative")
    matched_new  = sum(1 for ik in match_per_ik14 if targets.get(ik) == "tms_stripped")
    print(f"  From non-derivative: {matched_orig}")
    print(f"  From TMS-stripped (new): {matched_new}")

    spectra_orig = sum(match_per_ik14[ik] for ik in match_per_ik14 if targets.get(ik) == "non_derivative")
    spectra_new  = sum(match_per_ik14[ik] for ik in match_per_ik14 if targets.get(ik) == "tms_stripped")
    print(f"  Spectra from non-derivative: {spectra_orig:,}")
    print(f"  Spectra from TMS-stripped: {spectra_new:,}")

    # Write matching log
    with open(MATCHING_LOG, "w", newline="") as f:
        writer = csv.writer(f)
        writer.writerow(["inchikey_14", "source", "nist_wiley_count", "matched"])
        for ik14, source in sorted(targets.items()):
            count = match_per_ik14.get(ik14, 0)
            writer.writerow([ik14, source, count, "yes" if count > 0 else "no"])

    # Stats
    counts = list(match_per_ik14.values())
    if counts:
        print(f"\nSpectra per compound: min={min(counts)}, median={sorted(counts)[len(counts)//2]}, "
              f"mean={sum(counts)/len(counts):.1f}, max={max(counts)}")

    # v1 vs v2 comparison
    print(f"\n=== v1 vs v2 Comparison ===")
    print(f"  v1: 346 compounds, 2,346 spectra")
    print(f"  v2: {len(match_per_ik14)} compounds, {matched_count:,} spectra")
    print(f"  New compounds: +{matched_new}")
    print(f"  New spectra: +{matched_count - 2346:,}")

    print("\nDone.")

if __name__ == "__main__":
    main()
