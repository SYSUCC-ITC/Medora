# MEDORA

Code, source data and demonstration materials for the paper:

> Feng C, Zhao Z, Liao L, et al. **Towards democratized clinical AI: a workflow-driven modular framework for agile multi-task agent deployment using real-time patient data.** (2026)

MEDORA (**M**odular & **E**xtensible **D**ynamic **O**rchestration for **R**eal-time **A**I in medicine) is a workflow-driven framework that turns general-purpose large language models into multi-scenario clinical agents through non-invasive, real-time coupling with existing hospital infrastructure.

## Repository structure

| Directory | Contents |
| --- | --- |
| `data_visualization/` | Analysis scripts and source data underlying Fig. 2–5 and Extended Data Fig. 6–7, organised one folder per panel group (`Fig2/`, `Fig3/Fig3-c/` … `Fig5/`). Each folder holds the figure script together with the data it reads. |
| `medora_usage_instructions/` | Supplementary Methods — MEDORA platform user manual (V3.2, PDF). |
| `video_demo/` | Screen recordings of clinicians operating MEDORA from the desktop client (`PC`) and the mobile client (`mobile`). |

## Reproducing the figures

Each figure has its own script and data in the same folder. Scripts read their inputs by relative path, so set the working directory to the folder containing the script before running it:

```r
setwd("data_visualization/Fig3/Fig3-d")
source("Fig3-d.R")
```

Jupyter notebooks (`Fig3-c.ipynb`, `Fig3-d-TNM-clean.ipynb`, `Fig3-g.ipynb`) follow the same convention.

### Software

Python 3.11, R 4.5.0.

**R packages:** `readxl` 1.4.5, `dplyr` 1.2.1, `tidyr` 1.3.2, `writexl` 1.5.4, `ggplot2` 4.0.3, `scales` 1.4.0, `lme4` 2.0.1, `lmerTest` 3.2.1, `emmeans` 2.0.3, `performance` 0.16.0, `knitr` 1.51, `reshape2` 1.4.5, `pROC` 1.19.0.1, `igraph`, `ggraph`, `tidyverse`, `RColorBrewer`.

**Python packages:** `pandas` 2.2.2, `numpy` 1.26.4, `matplotlib` 3.9.2.

## De-identification of patient identifiers

All patient record numbers in the source data have been replaced by keyed-hash pseudonyms of the form `PT` followed by 12 hexadecimal characters (HMAC-SHA-256 under a secret key held by the authors).

The substitution is **consistent across files**: a given patient receives the same pseudonym in every dataset, so cross-file linkage is preserved — for example, the 524 patients common to `Fig3/Fig3-e/Fig3-e-data.xlsx` and `Fig4/Fig4-d/Fig4-VTE-agreement.xlsx` carry identical pseudonyms and can still be joined.

Because the hash key is not contained in this repository, the pseudonyms cannot be reversed to hospital record numbers, including by brute-force search over the identifier space.

The one exception is `Fig4/Fig4-e/Fig4-Trial Enroll QC-*.xlsx`, where records are numbered sequentially (`1`, `2`, `3` …) and carry no cross-file linkage to the other datasets.

In the video demonstrations (`video_demo/`), patient names, hospital record numbers and physician names were masked prior to publication.

## Platform access

As MEDORA is natively integrated with internal hospital infrastructure, the live operational environment cannot be shared externally. To support peer review, a public-facing instance of the platform has been established at <https://medora.sysucc.org.cn/login?language=en>, with a static, fully anonymised version of the patient datasets imported and the clinical agents used in this study re-established within it. Reviewer accounts have already been provided in the manuscript and in the point-by-point response. Other researchers may request access from the corresponding author.

## Contact

Corresponding authors:

- Y. Sun — <sunying@sysucc.org.cn>
- C. Li — <lichf@sysucc.org.cn>
- L. Li — <linfeng.li@yidutech.com>
