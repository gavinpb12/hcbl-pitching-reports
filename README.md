# HCBL Pitching Reports

A repeatable R reporting pipeline that turns pitch level data into a post-game report for a pitcher. I built this during my 2025 Data Analytics internship with the South Shore Clippers of the Hamptons Collegiate Baseball League (HCBL), and I produced 36 of these reports over the course of the season. The pitchers in this repository are real college players, so their names are replaced with initials. The data and analysis are otherwise unchanged. 

## Report contents

- Pitch usage, plus strike %, first-pitch strike %, whiff % and chase %, overall and with runners on
- Velocity by pitch type, and every fastball in order thrown with a trend line, to check fatigue
- Performance by pitch type against left- and right-handed batters
- Strike-zone heat maps for each pitch type
- Pitch mix in every ball-strike count
- A log of every hit allowed, with pitch, location, count and situation
- Written analysis, key takeaways, and next steps for the pitcher

## Organization

```
R/report_functions.R      All data cleaning, calculations, tables, and charts
reports/<outing>.Rmd      Picks the game file and pitcher, calls the functions, then I add the write-up
reports/<outing>.pdf      Rendered report
data/<game>.csv           Pitch level data for all pitchers in one game
```

## Reproducibility

Requirements: R (4.4 or later) and a LaTeX install for PDF output.

```r
install.packages(c("rmarkdown", "ggplot2", "dplyr", "tidyr", "gridExtra",
                   "flextable", "sqldf", "tinytex"))
tinytex::install_tinytex()   # skip if you already have LaTeX

# from the repository root
rmarkdown::render("reports/JA_vs_Breakers_7_16_25.Rmd")
```
