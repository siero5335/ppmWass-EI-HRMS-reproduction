#!/usr/bin/env python3

import csv
import sys
from collections import defaultdict

RECETOX_CSV    = "output/recetox_inchikeys.csv"
COMBINE_MSP    = "combine_ei.msp"
OUTPUT_MSP     = "output/combine_ei_matched.msp"
MATCHING_LOG   = "output/matching_log.csv"

def load_target_inchikeys(csv_path):
    targets = set()
    with open(csv_path, "r") as f:
        reader = csv.DictReader(f)
        for row in reader:
            ik14 = row["inchikey_14"].strip()
            if len(ik14) >= 14:
                targets.add(ik14)
    return targets

def parse_inchikey14(lines):
    for line in lines:
        stripped = line.strip()
        if stripped.lower().startswith("inchikey:"):
            val = stripped.split(":", 1)[1].strip()
            if len(val) >= 14:
                return val[:14]
    return None

def parse_name(lines):
    for line in lines:
        stripped = line.strip()
        if stripped.lower().startswith("name:"):
            return stripped.split(":", 1)[1].strip()
    return ""

def main():
    print("Loading RECETOX InChIKey14 targets...")
    targets = load_target_inchikeys(RECETOX_CSV)
    print(f"  Target InChIKey14 count: {len(targets)}")

    matched_count = 0
    total_entries = 0
    match_per_ik14 = defaultdict(int)

    print(f"Streaming {COMBINE_MSP} ...")

    with open(COMBINE_MSP, "r") as fin, open(OUTPUT_MSP, "w") as fout:
        current_lines = []

        for line in fin:
            if line.strip() == "":
                # End of entry
                if current_lines:
                    total_entries += 1
                    ik14 = parse_inchikey14(current_lines)
                    if ik14 and ik14 in targets:
                        matched_count += 1
                        match_per_ik14[ik14] += 1
                        for l in current_lines:
                            fout.write(l)
                        fout.write("\n")

                    if total_entries % 50000 == 0:
                        print(f"  Processed {total_entries:,} entries, matched {matched_count:,}")

                current_lines = []
            else:
                current_lines.append(line)

        # Handle last entry (no trailing blank line)
        if current_lines:
            total_entries += 1
            ik14 = parse_inchikey14(current_lines)
            if ik14 and ik14 in targets:
                matched_count += 1
                match_per_ik14[ik14] += 1
                for l in current_lines:
                    fout.write(l)
                fout.write("\n")

    print(f"\nTotal entries processed: {total_entries:,}")
    print(f"Matched entries: {matched_count:,}")
    print(f"Matched unique InChIKey14: {len(match_per_ik14)}")
    print(f"Unmatched target InChIKey14: {len(targets) - len(match_per_ik14)}")

    # Matching log
    print(f"\nWriting matching log to {MATCHING_LOG} ...")

    # Also load RECETOX names for the log
    recetox_names = {}
    with open(RECETOX_CSV, "r") as f:
        reader = csv.DictReader(f)
        for row in reader:
            ik14 = row["inchikey_14"].strip()
            if ik14 not in recetox_names:
                recetox_names[ik14] = row["recetox_name"]

    with open(MATCHING_LOG, "w", newline="") as f:
        writer = csv.writer(f)
        writer.writerow(["inchikey_14", "recetox_name", "nist_wiley_count", "matched"])
        for ik14 in sorted(targets):
            count = match_per_ik14.get(ik14, 0)
            name = recetox_names.get(ik14, "")
            writer.writerow([ik14, name, count, "yes" if count > 0 else "no"])

    # Summary statistics
    counts = list(match_per_ik14.values())
    if counts:
        print(f"\nMatched spectra per compound:")
        print(f"  Min: {min(counts)}")
        print(f"  Median: {sorted(counts)[len(counts)//2]}")
        print(f"  Mean: {sum(counts)/len(counts):.1f}")
        print(f"  Max: {max(counts)}")
        # Distribution
        print(f"\n  1 spectrum: {sum(1 for c in counts if c == 1)}")
        print(f"  2-5 spectra: {sum(1 for c in counts if 2 <= c <= 5)}")
        print(f"  6-10 spectra: {sum(1 for c in counts if 6 <= c <= 10)}")
        print(f"  11-20 spectra: {sum(1 for c in counts if 11 <= c <= 20)}")
        print(f"  21+ spectra: {sum(1 for c in counts if c >= 21)}")

    print("\nDone.")

if __name__ == "__main__":
    main()
