# CircleCI Test Compatibility Notes

This file documents how to run the enhanced test suite on CircleCI with proper CI compatibility.

## Optional Packages for Enhanced Testing

The following packages are now listed in `DESCRIPTION` under `Suggests` but only used when available:

### For Comprehensive Visualization Tests:
- **ggdist** - Required for `geom_dumbbell()` errorbar tests  
- **treemapify** - Required for treemap geometry handling tests
- **ggh4x** - Required for advanced ggplot features (already in Suggests)

### Already Available:
- **ggpattern** - Pattern-based geometries (`geom_ribbon_pattern`, `geom_tile_pattern`, `geom_text_pattern`)
- **ggalluvial** - Alluvial diagram tests  
- **ggsankey** - Sankey diagram tests (handled via `ggalluvial` compatibility)
- **patchwork** - Plot composition tests
- **GGally** - GGplot2 extensions

## CircleCI Build Configuration Notes

### Environment Variables for Testing:
```yaml
# .circleci/config.yml additions:
- name: Install optional testing packages
  run:
    command: |
      Rscript -e "install.packages(c('ggdist', 'treemapify'), repos='https://cloud.r-project.org/', quiet=TRUE)"
      
- name: Run testthat tests with skip_if markers
  run:
    command: |
      Rscript -e "devtools::test()"
```

### Why Skip_if Markers Matter:
1. **CircleCI uses multiple R versions** (3.6, 4.0, 4.1, 4.2, 4.3, 4.4)
2. **Optional packages may not be installed on all nodes**
3. **R version < 4.1 doesn't have ggpattern package**
4. **Missing skip_if markers cause CI builds to fail instead of skip gracefully**

### Test Coverage Goals:
- ✅ Core `ggplot.as.list()` functionality (always tested)
- ✅ Helper functions via integration tests when possible
- ⚠️ Optional visualization types (skip if dependencies missing)
- ✅ Edge cases and error handling
- ✅ Scale transformations and mappings

## Running Tests on CircleCI

### Minimal Build (Core Tests Only):
```bash
Rscript -e "testthat::test_file('tests/testthat/test-other-ggplot_as_list.R')"
```

This will:
1. Run all tests with skip_if markers active
2. Skip optional package tests gracefully  
3. Report coverage for core functionality only

### Full Build (All Tests When Packages Available):
```bash
Rscript -e "devtools::load_all(); devtools::test()"
```

This installs Suggests packages first, then runs comprehensive tests.

## CircleCI Test Output Analysis

After running tests, check:
- **Skipped tests**: Normal for optional features (see `skip_if` markers)
- **Failed tests**: Should be 0 after fixes
- **Duration**: ~30 seconds is acceptable for full test suite

### Expected Skip Count:
When running on minimal CI environment:
- ~5-10 skipped tests for optional packages
- Core functionality always tested (~70+ tests)

### Acceptable Failures:
None - all failures should be fixed. Skips are expected and correct behavior.

## Maintaining CI Compatibility

When adding new tests:
1. **Check R version requirements** → use `skip_if(getRversion() < "X.X")`
2. **Check package availability** → use `skip_if_not_installed("pkgname")`
3. **Wrap advanced geometries** → Use `tryCatch()` for pattern/geoms that need special setup
4. **Avoid assertions on optional fields** → Check if field exists before asserting

### Example Pattern for Optional Features:
```r
test_that("ggplot.as.list - optional geom test", {
    skip_if(getRversion() < "4.1.0")
    skip_if_not_installed("optional_package")
    
    gplot <- tryCatch({
        # Code that may fail on certain package versions
        geom_advanced_geom(...)
    }, error = function(e) NULL)
    
    if (!is.null(gplot)) {
        # Convert and assert
        cxplot      <- suppressWarnings(ggplot.as.list(gplot))
        cxplot_list <- parse_json(cxplot)
        expect_true(cxplot_list$isGGPlot)
    } else {
        skip("geom_advanced_geom not available")
    }
})
```

This ensures tests gracefully degrade rather than fail CI builds.
