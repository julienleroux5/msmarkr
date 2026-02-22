# msmarkr: Marker Table Processing Package

## Overview

`msmarkr` is an R package for processing and analyzing marker tables exported from Waters UNIFI and other mass spectrometry data processing software. The package provides a comprehensive set of functions for data loading, preprocessing, statistical analysis, and visualization, along with an interactive Shiny application.

## Installation

You can install the development version from GitHub:

```r
# install.packages("devtools")
devtools::install_github("julienleroux5/markertable-pkg")
```

## Features

### Data Loading
- Import marker tables from UNIFI CSV files
- Import feature tables from MZmine CSV files
- Import patRoon featureGroups objects from RDS files
- Automatic data structure preparation and metadata extraction

### Data Preprocessing
- Replicate filtering to remove unreliable markers
- Blank sample subtraction
- Internal standard normalization
- Total intensity normalization
- Zero value replacement with minimum values

### Statistical Analysis
- Principal Component Analysis (PCA) with scaling options
- Orthogonal Partial Least Squares Discriminant Analysis (OPLS-DA)
- Fold change analysis between sample groups
- Summary statistics and data distribution analysis

### Visualization
- Interactive PCA score plots and scree plots
- OPLS-DA score plots and S-plots
- Kendrick mass defect analysis and visualization
- Distribution plots for m/z, retention time, drift time, and intensity
- Box plots, bar charts, and scatter plots
- 3D PCA visualization

### Interactive Application
- Comprehensive Shiny application with multiple analysis modules
- User-friendly interface for all analysis workflows
- Real-time visualization and data exploration
- Export capabilities for analysis results

## Usage

### Basic Usage

```r
library(msmarkr)

# Load data from UNIFI CSV
data <- fread("markertable.csv")
mt_data <- markertable_prep(data, "markertable.csv")

# Apply preprocessing
filtered_data <- repfilter(mt_data[[1]], mt_data[[2]], mt_data[[3]])
normalized_data <- TINormalization(filtered_data[[2]])

# Perform PCA
pca_result <- pcaCalc(list(normalized_data), scale = TRUE)

# Create PCA plot
pca_plot <- pcaIndPlot(pca_result, 1, 2, mt_data[[3]])
print(pca_plot)
```

### Running the Shiny Application

```r
library(msmarkr)

# Launch the interactive application
run_markertable_app()
```

## Package Structure

- `load_data.R`: Functions for loading and preparing marker table data
- `preprocessing.R`: Data preprocessing and normalization functions
- `summary_stats.R`: Summary statistics and basic visualization functions
- `statistical_analysis.R`: PCA and OPLS-DA analysis functions
- `visualization.R`: Additional visualization functions
- `kendrick_analysis.R`: Kendrick mass defect analysis functions
- `run_app.R`: Function to launch the Shiny application
- `inst/shiny-app/`: Shiny application files

## Data Format

The package works with marker table data in a specific format:

- **Data matrix**: Contains intensity values for each marker across samples
- **Variable metadata**: Contains information about each marker (PrimaryId, m/z, retention time, drift time, etc.)
- **Sample metadata**: Contains information about each sample (sample name, group ID, sample type)
- **Marker table metadata**: Contains information about the marker table itself

## Examples

See the package vignettes for detailed examples and workflows:

```r
browseVignettes("msmarkr")
```

## Dependencies

The package depends on several R packages:

- **Core dependencies**: data.table, dplyr, magrittr, plotly, ggplot2
- **Statistical analysis**: Morpho, muma
- **Mass spectrometry**: Rdisop
- **Shiny application**: shiny, bs4Dash, DT, shinyjs

## License

This package is licensed under the MIT License.

## Citation

If you use `msmarkr` in your research, please cite:

```
Le Roux J. (2024). msmarkr: An R package for marker table processing and analysis.
```

## Support

For issues, questions, or feature requests, please open an issue on the GitHub repository.

## Acknowledgments

This package was developed with support from [your institution/organization].

---

*Last updated: 2024-02-20*