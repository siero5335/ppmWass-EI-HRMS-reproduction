#!/usr/bin/env python3

import csv
from rdkit import Chem
from rdkit.Chem import AllChem, RWMol
from rdkit.Chem.inchi import MolToInchi, InchiToInchiKey

INPUT_CSV  = "output/recetox_derivatives.csv"
OUTPUT_CSV = "output/recetox_derivatives_stripped.csv"


def strip_tms_tbdms(smiles):
    mol = Chem.MolFromSmiles(smiles)
    if mol is None:
        return None

    # SMARTS for TMS group: Si bonded to exactly 3 methyls and one heteroatom (O or N)
    # TMS-O: [Si](-C)(-C)(-C)-[O,N]
    # TBDMS: [Si](-C)(-C)(-C(C)(C)C)-[O,N] (t-Bu + 2 Me)
    # We'll use a simpler approach: find all Si atoms and remove them with their C-only branches

    edit_mol = RWMol(mol)

    changed = True
    while changed:
        changed = False
        mol_tmp = edit_mol.GetMol()
        for atom in mol_tmp.GetAtoms():
            if atom.GetSymbol() != "Si":
                continue

            si_idx = atom.GetIdx()
            neighbors = atom.GetNeighbors()

            # Classify neighbors
            c_neighbors = []
            hetero_neighbors = []
            for nb in neighbors:
                if nb.GetSymbol() == "C":
                    c_neighbors.append(nb.GetIdx())
                elif nb.GetSymbol() in ("O", "N", "S"):
                    hetero_neighbors.append(nb.GetIdx())

            # TMS: Si with 3 C and 1 heteroatom
            # TBDMS: Si with 3 C (one is tBu) and 1 heteroatom
            # Also handle N-bis(TMS): Si with 3 C and 1 N
            if len(hetero_neighbors) >= 1 and len(c_neighbors) >= 2:
                # Remove Si and its C-branch atoms
                # Collect all atoms reachable from Si through C-only paths
                atoms_to_remove = set()
                atoms_to_remove.add(si_idx)

                def collect_c_branch(start_idx, from_idx):
                    """Collect C atoms in branch from Si"""
                    stack = [(start_idx, from_idx)]
                    branch = set()
                    while stack:
                        idx, parent = stack.pop()
                        a = mol_tmp.GetAtomWithIdx(idx)
                        if a.GetSymbol() != "C":
                            continue
                        # Check: only follow C atoms that are part of the silyl group
                        # (all neighbors except parent should be H or C going deeper)
                        non_parent_heavy = [
                            n for n in a.GetNeighbors()
                            if n.GetIdx() != parent and n.GetIdx() != si_idx
                        ]
                        all_ch = all(n.GetSymbol() in ("C", "H") or n.GetIdx() in branch
                                     for n in non_parent_heavy)
                        if all_ch:
                            branch.add(idx)
                            for n in non_parent_heavy:
                                if n.GetIdx() not in branch and n.GetSymbol() == "C":
                                    stack.append((n.GetIdx(), idx))
                    return branch

                for c_idx in c_neighbors:
                    branch = collect_c_branch(c_idx, si_idx)
                    atoms_to_remove.update(branch)

                # Remove atoms (from highest index to lowest)
                for idx in sorted(atoms_to_remove, reverse=True):
                    edit_mol.RemoveAtom(idx)
                changed = True
                break  # restart since indices changed

    try:
        Chem.SanitizeMol(edit_mol)
        stripped_smiles = Chem.MolToSmiles(edit_mol)
        return stripped_smiles
    except Exception:
        return None


def smiles_to_inchikey14(smiles):
    """SMILES -> InChIKey14"""
    mol = Chem.MolFromSmiles(smiles)
    if mol is None:
        return None
    try:
        inchi = MolToInchi(mol)
        if inchi is None:
            return None
        ik = InchiToInchiKey(inchi)
        return ik[:14] if ik else None
    except Exception:
        return None


def main():
    results = []
    success = 0
    fail = 0
    no_smiles = 0

    with open(INPUT_CSV, "r") as f:
        reader = csv.DictReader(f)
        for row in reader:
            name = row["id"]
            smiles = row["smiles"].strip()
            orig_ik = row["inchikey"].strip()

            if not smiles:
                no_smiles += 1
                results.append({
                    "id": name, "orig_smiles": "", "stripped_smiles": "",
                    "orig_inchikey": orig_ik, "parent_inchikey14": "",
                    "status": "no_smiles"
                })
                continue

            stripped = strip_tms_tbdms(smiles)
            if stripped is None:
                fail += 1
                results.append({
                    "id": name, "orig_smiles": smiles, "stripped_smiles": "",
                    "orig_inchikey": orig_ik, "parent_inchikey14": "",
                    "status": "strip_failed"
                })
                continue

            ik14 = smiles_to_inchikey14(stripped)
            if ik14 is None:
                fail += 1
                results.append({
                    "id": name, "orig_smiles": smiles, "stripped_smiles": stripped,
                    "orig_inchikey": orig_ik, "parent_inchikey14": "",
                    "status": "inchikey_failed"
                })
                continue

            success += 1
            results.append({
                "id": name, "orig_smiles": smiles, "stripped_smiles": stripped,
                "orig_inchikey": orig_ik, "parent_inchikey14": ik14,
                "status": "ok"
            })

    # Write output
    with open(OUTPUT_CSV, "w", newline="") as f:
        writer = csv.DictWriter(f, fieldnames=[
            "id", "orig_smiles", "stripped_smiles",
            "orig_inchikey", "parent_inchikey14", "status"
        ])
        writer.writeheader()
        writer.writerows(results)

    print(f"Total: {len(results)}")
    print(f"  Success: {success}")
    print(f"  Failed: {fail}")
    print(f"  No SMILES: {no_smiles}")

    # Unique parent InChIKey14
    parent_iks = set(r["parent_inchikey14"] for r in results if r["status"] == "ok")
    print(f"\nUnique parent InChIKey14: {len(parent_iks)}")

    # Show some examples
    print("\nExamples:")
    for r in results[:10]:
        if r["status"] == "ok":
            print(f"  {r['id']}")
            print(f"    orig:     {r['orig_smiles'][:60]}...")
            print(f"    stripped: {r['stripped_smiles']}")
            print(f"    parent IK14: {r['parent_inchikey14']}")


if __name__ == "__main__":
    main()
