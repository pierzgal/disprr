# disprr

Simulate proportional representation election results and compute
disproportionality measures.

## Overview

**disprr** provides tools for:

- **Seat apportionment** using 11 divisor methods (D'Hondt, Sainte-Lague,
  Webster, Huntington-Hill, Adams, and others) plus the Hamilton-Hare largest
  remainder method.
- **Election simulation** with configurable vote distributions -- independent
  counts (uniform, log-normal, exponential) or compositional Dirichlet models:
  with the Taagepera-Allik rule as mean shares, or uniform on the simplex
  (every vector of vote shares equally likely) -- plus multi-district
  scenarios and electoral thresholds.
- **Disproportionality analysis** including per-party seat excess measures and
  aggregate indexes (Gallagher, Loosemore-Hanby, Sainte-Lague, ENPP).
- **Seat bias by party**: average seat bonus of each party, seats won as a
  party's vote share changes, and the theoretical seat biases of Schuster et
  al. (2003).
- **Electoral rules**: average disproportionality for different numbers of
  districts and for different electoral thresholds, with the share of votes for
  parties without seats.
- **Visualization** of disproportionality across district magnitudes and
  apportionment methods.

## Installation

Install the development version from GitHub:

```r
# install.packages("pak")
pak::pak("pierzgal/disprr")
```

To include the user-guide vignette, use `remotes` instead:

```r
# install.packages("remotes")
remotes::install_github("pierzgal/disprr", build_vignettes = TRUE)
vignette("disprr")   # open the user guide
```

## Quick start

### Apportion seats

```r
library(disprr)

# D'Hondt method
divisorMethods(
  parties = c("A", "B", "C", "D"),
  votes   = c(100000, 80000, 30000, 20000),
  seats   = 10,
  method  = "dh"
)

# Sainte-Lague method
divisorMethods(
  parties = c("A", "B", "C", "D"),
  votes   = c(100000, 80000, 30000, 20000),
  seats   = 10,
  method  = "sl"
)

# Hamilton-Hare largest remainder
LR_Hamilton(
  parties = c("A", "B", "C", "D"),
  votes   = c(100000, 80000, 30000, 20000),
  seats   = 10
)
```

### Available apportionment methods

| Code         | Method                    | Notes                                |
|:-------------|:--------------------------|:-------------------------------------|
| `"dh"`       | D'Hondt                   | = Jefferson (`"jef"`) = H-B (`"hb"`) |
| `"sl"`       | Sainte-Lague              | = Webster (`"wb"`)                   |
| `"msl"`      | Modified Sainte-Lague     | First divisor 1.4                    |
| `"danish"`   | Danish Sainte-Lague       | Divisors: 1, 4, 7, 10, ...          |
| `"hsl"`      | Modified Sainte-Lague     | First divisor 1.5                    |
| `"imperiali"`| Imperiali (divisor)       | Not the Imperiali quota              |
| `"hh"`       | Huntington-Hill           | U.S. House apportionment             |
| `"ad"`       | Adams                     | Smallest divisors                    |
| `"wb"`       | Webster                   | Equivalent to Sainte-Lague           |
| `"jef"`      | Jefferson                 | Equivalent to D'Hondt                |
| `"hb"`       | Hagenbach-Bischoff        | Equivalent to D'Hondt                |
| `"hamilton"` | Hamilton-Hare (LR)        | Via `LR_Hamilton()`                  |

### Run a simulation

```r
# Simulate 100 elections with 5 parties, comparing methods
result <- Disp2(
  seed = 42,
  np   = 5,
  ne   = 100,
  minTS = 3,
  maxTS = 20,
  methods = c("dh", "sl", "hamilton", "hh")
)

# Plot Gallagher index across district magnitudes
plots <- plot_Disp2(data = result)
plots$plot_GHI
```

### Seat bias by party

```r
run <- function(formula) {
  simulate_E(seed = 1, dist = "dirichlet", np = 5, nd = 1, ne = 200,
             TS = 20, formula = formula)
}
plot_seat_bonus("D'Hondt" = run("dh"), "Sainte-Lague" = run("sl"))

# Seats won as one party's vote share moves from 0 to 1
plot_seat_staircase(c(48000, 31000, 21000), seats = 5,
                    method = c("dh", "sl"))
```

### Number of districts and electoral threshold

```r
# The same 200 seats in 1, 2, 5, ... districts
curve <- magnitude_curve(seed = 1, np = 8, ne = 100, TS = 200)
plot_magnitude_curve(curve)

# Thresholds from 0% to 10% in the whole country
curve <- threshold_curve(seed = 1, np = 8, nd = 10, ne = 100, TS = 200)
plot_threshold_curve(curve)
```

### Vote-distribution models

```r
# Expected vote shares for a 5-party system (Taagepera-Allik rule)
taagepera_allik(5)

# Simulate with the Dirichlet model (Taagepera-Allik mean shares)
result_dir <- Disp2(
  seed = 42, np = 5, ne = 100,
  dist = "dirichlet", phi = 20, votes_per_district = 100000,
  methods = c("dh", "sl", "hamilton", "hh")
)

# Or with the uniform-on-simplex benchmark
result_us <- Disp2(
  seed = 42, np = 5, ne = 100,
  dist = "uniform_simplex", votes_per_district = 100000,
  methods = c("dh", "sl", "hamilton", "hh")
)
```

## Testing

Run the test suite:

```r
devtools::test()
```

## Dependencies

- **ggplot2** (>= 3.4.0) -- visualization
- **gtools** (>= 3.5.0) -- Dirichlet draws and mixed sorting

## Citation

If you use this package in research, please cite it. `citation("disprr")` gives
the reference for the installed version:

```
Pierzgalski, M. (2026). disprr: Simulate Proportional Representation
Election Results and Compute Disproportionality Measures. R package
version 0.5.0. https://github.com/pierzgal/disprr
```

## License

GPL (>= 3)
