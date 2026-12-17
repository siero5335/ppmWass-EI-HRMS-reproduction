# Controlled-subset reconstruction scripts

These six files are retained as historical provenance for constructing the
RECETOX-to-NIST/Wiley controlled subset. They are not a currently runnable,
end-to-end reconstruction recipe for this bundle.

## Required inputs and software

- The scripts assume a single working directory containing
  `RECETOX_merged.msp`, `combine_ei.msp`, and a pre-existing writable `output/`
  directory. The private historical bundle stores the RECETOX input at
  `inputs/RECETOX_merged.msp` (SHA-256
  `e7b88e5a1887ad361ff3bfd865240f3a8b5533515a17eea9884a6ad111046cc6`).
- `combine_ei.msp` is the complete candidate library assembled from locally
  licensed NIST 2020 and Wiley commercial EI collections. It is not included
  in the bundle and must be reconstructed by a user who holds both licences;
  the source file inspected on 2026-07-19 was 508201307 bytes with SHA-256
  `c819da488b5d1a46bfbab609668fdfee8d0d8900ad1c006cd38c0fd741795134`.
  The private bundle’s `inputs/combine_ei_matched_v3.msp` is only the selected output,
  not a substitute for the complete candidate library, and remains
  licence-sensitive and non-redistributable.
- `03_strip_tms_inchikeys.py` also requires
  `output/recetox_derivatives.csv` with `id`, `smiles`, and `inchikey` columns.
  No retained script creates this input. The external file inspected on
  2026-07-19 was 31175 bytes with SHA-256
  `45e39a5081ebd9573a4d1b4903dc8bb47aaf00fb072e3f5e274806349e747a3c`.
- Scripts 01 and 06 call the historical R package `eihrmsSimilarity` directly.
  The audited bundle contains the renamed `ppmWass` 0.0.3 package, not a pinned
  `eihrmsSimilarity` environment. Exact historical execution therefore needs
  the original compatible package installation (observed as version 0.0.1),
  its R dependencies, and an independently recorded environment; silently
  substituting `ppmWass` is not an exact reconstruction.
- Python 3 suffices for scripts 02, 04, and 05. Script 03 additionally requires
  RDKit with working InChI support. Python, RDKit, InChI, R, and package
  versions were not pinned by these scripts.

## Chain limitations

Script 01 produces the non-derivative target list; script 03 transforms the
missing derivative input; script 05 combines non-derivative, stripped-parent,
and direct-derivative targets to produce the v3 matched MSP and log; and script
06 builds the RECETOX-side mapping. Scripts 02 and 04 are earlier v1/v2 passes,
not prerequisites for the v3 output. All paths are hard-coded and no script
creates `output/`, verifies input checksums, records commands or session state,
or supplies the missing derivative-extraction step.

The retained final artifacts match the Desktop copies inspected on 2026-07-19:
`recetox_inchikeys.csv` SHA-256
`28043df70fd850d89a8a89aabc356d5a667953e253dbcb1fafb74b4e00ef469e`,
`matching_log_v3.csv` SHA-256
`428974406de1792ded8dd89390f771e54c5e25c8f7c5e2dca09b60a35af944cf`,
`recetox_mapping_v3.csv` SHA-256
`3b2b00248f77d4cfa102627bfd9e8d54e5a88b6e69081e5f999eaa096ed63e97`,
and `combine_ei_matched_v3.msp` SHA-256
`a3609e55d5655168d4ddec82cd4c2a764ec6c505eeaedf503c34b0f4e158a03f`.
Those output checks do not fill the missing inputs or establish that the chain
can be rerun byte-for-byte from this bundle.
