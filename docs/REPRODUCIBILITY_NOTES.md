# Reorganization and source-selection notes

## Source files used

- `STAT 431 Final Project.R`: source for Figures 2(a)–2(d), Figure 3, the dataset preparation stage, Figures 4(a)–4(d), and the original supplementary analyses D1–D7 and D9. Its former C8 maximum-posterior-variance section was not used.
- `Figure5_Final_Corrected(2).R`: canonical Figure 5 IVR experiment source.
- `Figure5_Individual_Panels(2).R`: canonical individual Figure 5 panel styling and plotting functions.
- `Figure6_Final_Corrected(1).R`: canonical Figure 6 analysis source.
- `Figure6_Plot_Only(1).R`: canonical Figure 6 plotting layout and CSV-based drawing functions.
- The final IVR reconstruction appended to the monolithic project script was used for Appendix D8, with the broken dependency on a hard-coded `Figure5_Final_Corrected.R` filename replaced by the included `R/figure5_core_for_D8.R` helper.

## Deliberately excluded source variants

- `C8_Figure_Redraw(1).R` represents the earlier maximum-posterior-variance C8 figure and expects older CSV inputs. It is not the final IVR diagnostic and is therefore excluded.
- `Figure6_Final(2).R` is an older Figure 6 variant. The corrected source uses `repeat_id`, avoiding use of R's reserved word `repeat` as a data-frame field, and is used as the canonical analysis source.

## Appendix relabeling

The report's supplementary-results appendix was moved from Appendix C to Appendix D. The scripts therefore rename C1–C9 references and generated output filenames to D1–D9. D8 uses the final integrated variance reduction method, not maximum posterior variance.

## Reproducibility boundaries

- Raw UCI data are downloaded by `scripts/00_prepare_dataset.R`; no data files are bundled.
- D4 creates the fixed formulation-grouped split used by D5–D9 and the Figure 5/6 analyses.
- Figure 5 and Figure 6 analyses are separated from their individual plotting scripts.
- D8 reconstructs the IVR scoring path from the Figure 5 archive and verifies each selected-ID sequence. It requires the same input data and a completed Figure 5 archive.
- All scripts expect to be run from the repository root.
