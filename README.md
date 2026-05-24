# tumortools

`tumortools` is an R package for loading, cleaning, summarising and visualising tumor growth data from Excel files.

## Installation

```r
devtools::install_github("FilipNoijons/tumortools")
```

## Usage

```r
library(tumortools)

example_file <- system.file("extdata", "tumor_data.xlsx", package = "tumortools")

tumor_data <- load_tumor_data(example_file)
filtered_data <- filter_tumor_data(tumor_data)
tumor_summary <- summarise_tumor_growth(filtered_data)

plot_individual_tumors(filtered_data, group = "Control")
plot_group_mean_sem(tumor_summary)
```

## Functions

- `load_tumor_data()` loads tumor data from Excel.
- `filter_tumor_data()` removes missing tumor volumes.
- `summarise_tumor_growth()` calculates mean tumor volume and SEM.
- `plot_individual_tumors()` plots individual tumor growth.
- `plot_group_mean_sem()` plots group mean tumor growth with SEM.

## Vignette

```r
browseVignettes("tumortools")
```

## Author

Filip Noyons
