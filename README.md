# CDNN-Dx: Cognitive Diagnostic Neural Network for Physics Misconception Diagnosis

Analysis code and R Shiny application from the doctoral dissertation of **Mutmainna** (Educational Research and Evaluation, Universitas Negeri Yogyakarta).

CDNN combines a cognitive diagnostic model (CDM) and an artificial neural network (ANN) in two stages to diagnose misconceptions about Newtonian mechanics from multiple-choice responses to the Force Concept Inventory (FCI).

- **Online application:** https://ib8qz7-mutmainna-mutmainna02022.shinyapps.io/cdnn-dx/
- **Dataset:** Mutmainna (2026). *Students' Multiple Choice Responses for Learning Analytics in Physics Education Research (SMCR-LAPER) Dataset* (Version 6). Mendeley Data. https://doi.org/10.17632/j6x6n422sh.6

## Repository structure

```
analysis/
  01_RQ1_validasi_instrumen.Rmd      RQ1 content validity, CFA, CTT, IRT, reliability,
                                     criterion validity (FCI-FMCE), Q-matrix validation, MMA
  02_RQ1g_uji_hierarki_Qmatrix.Rmd   RQ1g hierarchical vs non-hierarchical attribute structure
  03_RQ2_RQ3_CDNN.Rmd                RQ2 and RQ3 CDM calibration (G-DINA / DINA), ANN (nnet),
                                     nested 5x5 cross-validation, evaluation, Shiny export
app/
  app.R                              CDNN-Dx R Shiny application
  prediksi_cdnn.R                    prediction pipeline for new response data
  skor_cdm_app.R                     CDM scoring used by the prediction pipeline
```

## Method summary

| Component | Setting |
|---|---|
| Stage 1 CDM | G-DINA, non-hierarchical Q-matrix, 6 attributes |
| Stage 2 CDM | DINA per attribute, misconception codes retained only when supported by a selected distractor |
| ANN | `nnet`, one hidden layer, softmax output, 157 input features |
| Validation | Nested cross-validation 5 x 5, calibration and cut points computed within training folds |
| Primary metric | Quadratic weighted kappa (QWK), with Brier score and bootstrap confidence intervals |

## Files not included

The following files are intentionally excluded to protect FCI test security (AAPT/PhysPort terms of use) and participant privacy.

- FCI item text and the answer key
- Option-level Q-matrix and distractor-to-misconception mapping
- Raw and per-student response files used during analysis
- Trained model object (`model_cdnn_final.rds`), which contains the answer key
- Application login file and knitted HTML outputs

Because of these exclusions the code documents the full analysis but cannot be run end to end without the restricted files. Researchers with legitimate access to the FCI may contact the author to request the Q-matrix and mapping files.

## Requirements

R 4.6.0. Packages for the application are `shiny`, `shinydashboard`, `ggplot2`, `dplyr`, `tidyr`, `DT`, `readxl`, `writexl`, `nnet`, `digest`, `mirt`, `lavaan` and `semPlot`. Packages for each analysis file are loaded at the top of that file.

## Citation

If you use this code, please cite the dissertation and the dataset above. See `CITATION.cff`.

## License

Code is released under the MIT License. See `LICENSE`.

---

**Ringkasan (Bahasa Indonesia).** Repositori ini berisi kode analisis data dan aplikasi R Shiny CDNN-Dx dari disertasi Mutmainna (PEP, Universitas Negeri Yogyakarta). Teks butir FCI, kunci jawaban, Q-matrix tingkat opsi, data per mahasiswa dan objek model tidak disertakan untuk menjaga keamanan instrumen dan kerahasiaan responden.
