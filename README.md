# STI Dashboard Generation in R

---

Authored by Stephanie Iorga and Julie (Jules) Gilbert, MI-Support, [MICOM](https://www.micom-insight.net/)

This repository contains code that allows users to create of a monthly report tracking sexually transmitted infections such as Chlamydia and Gonorrhea.

It was originally developed in early 2025 as a MI-Support project in collaboration with a Michigan local health department and edited to contain simulated data in November 2026.

---

## How to Run the Disease Report

### Environment setup

First, install R and RStudio. [Instructions are provided by Posit here.](https://posit.co/download/rstudio-desktop/)

Second, install R necessary R libraries by running the following code in [Rstudio's R console](https://docs.posit.co/ide/user/ide/guide/code/console.html):
```r
install.packages(c(
  "tidyverse", "here", "gt", "plotly", "zoo", "sf", "leaflet", "leaflet.extras",
  "reshape2", "viridis", "tigris"
))
```

### Run the Disease Report

Step 1: Open `Disease_Report.qmd` in the [RStudio source pane](https://docs.posit.co/ide/user/ide/guide/ui/ui-panes.html).

Step 2: Click the button with the blue arrow that says 'Render'

<img src="accessory_files/rstudio_render_button.png" alt="" width="800"/>

For more detailed instructions on creating and rendering a Quarto Document in R Studio, see the [Using R section of the Quarto Guide](https://quarto.org/docs/computations/r.html).

---

