# jasp2rmarkdown

Convert JASP `.jasp` analysis files to reproducible R Markdown reports.

## Installation

Install from GitHub:

```r
# install.packages("remotes")
remotes::install_github("giladfeldman/jasp2rmarkdown", subdir = "pkg/jasp2rmarkdown")
```

## Quick Start

```r
library(jasp2rmarkdown)

# One-step conversion: .jasp file to R Markdown lines
rmd_lines <- generate_rmd("my_analysis.jasp")
writeLines(rmd_lines, "my_analysis.Rmd")

# Or use the pipeline step-by-step:
temp_dir <- extract_jasp("my_analysis.jasp")
analyses <- read_analyses(temp_dir)
data     <- read_jasp_data(temp_dir)
r_code   <- map_analysis(analyses[[1]])
```

## Features

- **Parse .jasp files**: extracts data and analysis configurations from JASP
  archives (ZIP files containing SQLite databases and JSON metadata).
- **Three data backends**: modern SQLite (93% of files), legacy xdata.json
  (7%), and CSV fallback.
- **80+ analysis mappings**: JASP analysis names mapped to their R package
  equivalents (`jaspTTests`, `jaspAnova`, `jaspRegression`,
  `jaspMetaAnalysis`, and more).
- **Heuristic fallback**: analyses not in the explicit map are matched by
  name patterns to the correct JASP R package.
- **Reproducible output**: generated R Markdown includes YAML header, setup
  chunk with JASP compatibility patches, data loading, and analysis sections.

## License

MIT
