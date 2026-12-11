# BookMark2PL

**BookMark2PL: A Shiny Application for Two-Parameter Logistic Item Calibration, EAP Scoring, and Empirical Bookmark ($RP_{67}$) Standard Setting**

## Overview and Purpose
`BookMark2PL` is an open-source, code-free R Shiny web application designed for psychometricians, researchers, and educational assessment practitioners. It provides an integrated workflow for:
1. **2PL IRT Calibration & EAP Scoring:** Marginal maximum likelihood (EM) estimation of item discrimination ($a_j$) and difficulty ($b_j$) parameters alongside Expected A Posteriori (EAP) latent ability estimates ($\hat{\theta}_i$) using the `mirt` package.
2. **Empirical Bookmark ($RP_{67}$) Standard Setting:** Automated construction of the Ordered Item Booklet (OIB) based on a 67% response probability criterion ($\theta_{j,67} = b_j + \ln(0.67/0.33)/a_j$) and detection of natural gaps between adjacent items to establish objective cut-scores.
3. **TCC Mapping & Subgroup Profiling:** Conversion of latent cut-scores to expected true scores via the Test Characteristic Curve (TCC), proficiency tier classification, interactive Plotly visualizations, and multi-sheet `.xlsx` report export.

The application includes a built-in 27-item empirical computer-based testing (CBT) benchmark dataset ($N = 1,399$) for immediate testing and replication.

## System Requirements
- **R** version $\ge 4.0.0$
- Required R packages:
  ```r
  install.packages(c(
    "shiny", "shinydashboard", "DT", "plotly",
    "mirt", "readxl", "writexl", "dplyr"
  ))
  ```

## Running Locally in RStudio / R
1. Place `app.R` and `README.md` in a local directory named `BookMark2PL`.
2. Open R or RStudio, set your working directory to the `BookMark2PL` folder, and run:
   ```r
   shiny::runApp()
   ```
3. Alternatively, open `app.R` in RStudio and click the **Run App** button in the top-right corner of the source editor.

## Author & Citation
- **Author:** Ahmad (Universitas Negeri Yogyakarta / Universitas Bumigora, Indonesia)
- **Live Web Application:** https://ahmad-measurement.shinyapps.io/BookMark2PL/