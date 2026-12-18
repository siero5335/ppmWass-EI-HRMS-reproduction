# Nominal-mass sensitivity analysis (Tables S4–S6, Figure S1)

The nominal-mass comparison uses spectra from the licensed NIST 2020 and Wiley
EI libraries. These spectra, and files derived from them, cannot be
redistributed. The archived drivers verify
the original input hashes, package Git history, parser audit and a historical
manuscript checksum. A license alone does not supply those files. No private
bundle is distributed here.

For an authorized local reproduction, use a fresh working directory. Set
`PW_BUNDLE` to the absolute path of the original analysis bundle and
`PW_PACKAGE` to a clean ppmWass checkout at `c17d44d` or tag `v0.0.3`
(same file tree). From
the repository root, run `bash run_primary.sh` and then
`bash run_secondary.sh --with-licensed`. Keep the bundle outside the repository.
The launcher checks for the required files before computation.

The first two files below reside in `inputs/` and `inputs/provenance/`,
respectively. The last two reside in `benchmark_output_revised/` under
`controlled_prepared/` and `controlled_nominal_tol7000/`, respectively.

| File | SHA-256 | Origin |
|---|---|---|
| `combine_ei_matched_v3.msp` | `a3609e55d5655168d4ddec82cd4c2a764ec6c505eeaedf503c34b0f4e158a03f` | NIST/Wiley records matched to RECETOX identities (`subset_construction/`) |
| `recetox_mapping_v3.csv` | `3b2b00248f77d4cfa102627bfd9e8d54e5a88b6e69081e5f999eaa096ed63e97` | RECETOX-to-NIST/Wiley mapping (`subset_construction/06_recetox_mapping_v3.R`) |
| `controlled_nominal_spectra.rds` | `07c1a1d7e8bcf910442b3bca021a78eafeb80163103a97981670f0efbfb405bc` | Fixed 2,004-spectrum analysis population |
| `combined_retrieval_per_query_tol7000.csv` | `1249e6805473acf0f9a2be51e4a6209cc88f5d10d87cb961b04746fcea303448` | Query order of the original 7,000 ppm analysis |

The nominal scripts check the values of the first, third and fourth files
before they start. All four values were confirmed for the files used.

`run_nominal.sh` (called by `../../run_secondary.sh`) uses the existing
[locked drivers](commands) and runs them in order:

1. `prepare_nominal_setting_sensitivity.R`: builds the representations for the
   common settings of 1, 2,500, 5,000 and 7,000 ppm.
2. `compute_nominal_setting.R`: distances and retrieval at each setting.
3. `finalize_nominal_setting_sensitivity.R`: summary tables and the predefined
   0.005 rule for configuration dependence.
4. `run_nominal_sensitivity_bootstrap.R`: cluster bootstrap at the setting
   selected by the rule (5,000 ppm).

`subset_construction/` keeps the scripts that built the matched NIST/Wiley
subset. Its README explains why they are provenance records rather than a
runnable recipe.

Because they are derived from the licensed libraries, the results of this
analysis are not included in this folder; they are reported in Tables S4–S6.
