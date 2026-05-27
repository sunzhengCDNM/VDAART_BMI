# VDAART_BMI
Delivery Mode Matters: Impacts of Intrapartum Cesarean Delivery on Children’s BMI Development

# Code for: Delivery Mode Matters: Impacts of Intrapartum Cesarean Delivery on Children’s BMI Development

This repository contains the custom R scripts used for the statistical analysis and figure generation in the manuscript.

## 📊 Data Availability Statement

**Please note: This repository does not contain the input datasets.**

The data underlying this study originate from the VDAART cohort (part of the ECHO consortium) and contain sensitive human subject information, including longitudinal clinical covariates and microbiota sequencing data. 

Due to strict ethical and privacy regulations established by the Institutional Review Board (IRB) and the ECHO consortium, individual-level data cannot be deposited in public, open-access repositories. 

* **To access the data:** De-identified processed data and data dictionaries are available under controlled access. Researchers can request access by submitting a brief research proposal and a signed Data Use Agreement (DUA) to the corresponding author. ECHO consortium members can obtain the data directly from the ECHO Data Coordinating Center (DCC).

## 💻 Repository Contents

* `Code_for_all_figure.R`: The primary R script used to generate all main and supplementary figures (Figure 2-5). It includes detailed steps for:
  * BMI standard deviation score (SDS) calculation and pre-treatment.
  * T-tests, ANOVA, and Chi-square tests for demographic and clinical features.
  * Principal Coordinate Analysis (PCoA) visualization for Beta diversity.
  * Visualization of Random Forest machine learning models (AUC boxplots).
  * Pairwise Wilcoxon tests for conceptual summary figures.

*(Note: Upstream intermediate files such as `pcoa.pdf.pc` or `RandomForestRestus_all_10cv.txt` were generated via separate upstream modeling scripts as indicated in the R comments).*

## 🛠️ System Requirements & Dependencies

The script was developed and tested in `R`. To run the script, ensure you have the following R packages installed:

```R
install.packages(c("ggplot2", "tidyverse", "plyr", "ggsignif", "lme4", "lmerTest", "viridis", "dplyr", "pheatmap", "randomForest", "caret", "pROC"))

# Note: The 'childsds' package might need to be installed via CRAN or GitHub depending on your R version.
install.packages("childsds")
