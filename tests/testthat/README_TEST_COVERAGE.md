# Test Coverage for R Module Functions

This document describes unit tests created for three R source files and coverage recommendations.

## Files Tested

### 1. `R/locus_plots.R` (222 lines)

**Public API:**
- `cx_locus()` - Main locus plot creation function

**Internal Helpers:**
- `.cxLocusColumn()` - Constructs column track with data structure
- `.cxLocusBin()` - Constructs bin track structure  
- `.cxLocusGeneTrack()` - Constructs gene track structure

**Test File:** `test-other-locus_plots.R`

**Coverage Achieved:**
- All internal helpers tested with various parameters
- Edge cases (NA values, empty inputs, large coordinates)
- Integration tests combining multiple tracks

---

### 2. `R/ggplot_as_list.R` (1277+ lines)

**Public API:**
- `ggplot.as.list()` - Converts ggplot2 objects to list/JSON format
- `gg_matrix_as_list()` - Handles matrix-based plot structures
- `convertRowsToList()` - Row conversion helper utilities

**Test File:** `test-other-ggplot_as_list.R`

**Coverage Achieved:**
- Basic ggplot2 GeomPoint conversions
- Various geom types (lines, scatter with aesthetics)
- Complex plots with multiple layers and facets
- Edge cases (NA values, empty data)
- Serialization and conversion workflows

---

### 3. `R/internal_functionality.R` (283 lines)

**Public API:**
- `assertDataCorrectness()` - Data validation for canvasXpress graphs
- `assignCanvasXpressColnames()` - Assign column names to data frames/matrices
- `assignCanvasXpressRownames()` - Assign row names to data frames/matrices
- `convertRowsToList()` - Convert rows to list structure
- `setup_y()` - Prepare y-axis data
- `setup_x()` - Handle x-axis annotations
- `setup_z()` - Handle z-axis annotations

**Test File:** `test-other-internal_functionality.R`

**Coverage Achieved:**
- Graph type validation (Scatter, Histogram, Line, Bar, etc.)
- Data structure validation (data.frame, matrix, list)
- Network diagram node/edge data requirements
- Venn diagram specific requirements
- Column/row naming with existing or auto-generated names
- Data preparation for y/x/z axes
- Edge cases (mismatched dimensions, NULL inputs)

---

## How to Run Tests

### Once testthat and covr are installed:

```R
# Run all new tests
library(testthat)
test_dir("tests/testthat", filter = "^test-other-", reporter = "progress")

# Or run individual test files
test_file("tests/testthat/test-other-locus_plots.R")
test_file("tests/testthat/test-other-ggplot_as_list.R")  
test_file("tests/testthat/test-other-internal_functionality.R")

# Coverage analysis (requires covr)
library(covr)
package_coverage()
```

### Manual test execution:

```R
# Source the test file directly
source("tests/testthat/test-other-locus_plots.R")
source("tests/testthat/test-other-ggplot_as_list.R")
source("tests/testthat/test-other-internal_functionality.R")
```

---

## Coverage Thresholds

Based on `CIRCLE_CI_NOTES.md`, coverage should focus on:

1. **Core functionality only** - Essential functions and public APIs
2. **Skip optional features gracefully** - Tests should handle missing optional dependencies
3. **Report coverage for core functionality** - Focus on tested modules

---

## Test File Locations

- `tests/testthat/test-other-locus_plots.R`
- `tests/testthat/test-other-ggplot_as_list.R`
- `tests/testthat/test-other-internal_functionality.R`
- `tests/testthat/manual-coverage-report.R` - Coverage analysis script

---

## Notes

- All tests use `skip_if_not_installed()` for optional dependencies (ggplot2, etc.)
- Tests follow existing patterns in the project (`test-that/` directory)
- Helper files used: `helper-general.R`, `helper-ggplot-corpus.R`
- Manual code review recommended since covr is not currently available
