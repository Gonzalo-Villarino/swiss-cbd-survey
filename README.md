# Swiss CBD hemp flower survey — R figure scripts

R scripts for the cannabinoid figures accompanying a published collaborative study of commercial Swiss CBD hemp flowers.

## Published paper

**Villarino Pizarro et al. (2026).** [Genome-wide SNP genotyping and chemotype profiling of commercial Swiss CBD hemp flowers](https://doi.org/10.1186/s42238-026-00533-6). *Journal of Cannabis Research*. Published 23 November 2026.

[Read the open-access paper and supplementary data](https://doi.org/10.1186/s42238-026-00533-6) · [Citation metadata](CITATION.cff)

## My role and collaboration

I wrote the manuscript and developed Figures 1–3 and their R analysis/visualization workflows. **Marc W. Schmid performed the genomic analysis.** The paper reports a wider collaboration; its full author list and affiliations are given in the publication.

This repository contains the three R figure scripts listed below. It does not contain the genomic analysis pipeline or the complete analysis behind every figure in the paper.

## Start here

| Script | Purpose |
|---|---|
| [Fig01_GitHub.R](Fig01_GitHub.R) | CBD/THC distributions, ratios, and reference-threshold plots |
| [Fig02_GitHubR.R](Fig02_GitHubR.R) | Labelled versus measured CBD and paired comparisons |
| [Fig03_GitHub.R](Fig03_GitHub.R) | CBD–THC correlations and CBD decarboxylation distribution |

### Requirements and inputs

Use R with the packages imported by the scripts: `readxl`, `dplyr`, `tidyr`, `ggplot2`, `scales`, `readr`, `stringr`, `patchwork`, `janitor`, `broom`, `ggrepel`, and `tibble`.

The Excel inputs are **not bundled in this repository**. Each script currently contains a local input path that you must replace with your own compatible workbook. The publication's supplementary Excel files (Supplementary Materials 4–10) contain published data; their layout must be checked against each script's expected columns before use.

1. Install the required R packages.
2. Inspect the chosen script's input-reading section and supply the expected Excel workbook.
3. Replace `data_file` (Figures 1–2) or `data_path` (Figure 3).
4. Run the chosen script in R/RStudio or with `Rscript`.

Figures 1 and 3 save image/PDF outputs. Figure 2 displays the plot and prints statistical comparisons; its PNG export line is commented out and can be enabled.

The sections below describe the existing scripts. Reference lines and numerical annotations are part of those scripts; use the published article for the study's final interpretation.

## Outputs at a glance

| Script | Outputs and interpretation |
|---|---|
| `Fig01_GitHub.R` | Saves `Fig01_CBD_THC_Ratio_THCgroups.png` and `.pdf` in the current R working directory. Shows CBD/THC distributions, CBD:THC ratios and concentration bins. |
| `Fig02_GitHubR.R` | Displays labelled versus measured CBD; prints paired t-test and Wilcoxon summaries. PNG export is optional (commented out). |
| `Fig03_GitHub.R` | Saves `Composite_THCvsCBD__CBD_Decarb.png` and `.pdf` in `outputs_fig02b/` beside the input workbook. This folder name is retained from the original workflow. |

### Reading the existing plots

- Figure 1 computes the 80th and 90th CBD percentiles from its input. Its 6% and 20% CBD reference lines are analytical anchors in the original script, not legal CBD limits.
- Figure 1's THC bins are descriptive concentration categories; they should not all be interpreted as separate Swiss legal limits. Consult the paper for regulatory context.
- Figure 2 attempts to identify label and measured-CBD columns from their names; verify the matches before interpreting results.
- Figure 3 fits a linear regression of THC on CBD, reports its R² and regression p-value, and separately computes Spearman rank correlation. Its decarboxylation-percentage helper uses a magnitude heuristic; check the input units.

## Scope and reuse

The repository preserves figure-script examples, not a one-command reproduction package for every published result. No genomic pipeline or raw private inputs are included. The scripts have not been rerun as part of this documentation update.

The code is distributed under the existing [MIT license](LICENSE). Please cite the published paper when using these scripts; GitHub's **Cite this repository** control uses [CITATION.cff](CITATION.cff).
