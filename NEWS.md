# disprr 0.5.0

## New features

* `magnitude_curve()` and `plot_magnitude_curve()`: average Gallagher,
  Loosemore-Hanby and Sainte-Laguë index when the same number of seats is
  divided among more or fewer districts, for one or more methods.
* `threshold_curve()` and `plot_threshold_curve()`: average indexes and lost
  votes (votes for parties without any seat) for different electoral
  thresholds, in the whole country or in each district.

Both plots come from the disprr Shiny app. Existing functions and their results
are unchanged.


# disprr 0.4.1

* `divisorMethods()` is about five times faster in a test with 8 parties and 17
  seats, so simulations with many districts run faster too. Results and error
  messages are the same as in 0.4.0.


# disprr 0.4.0

This release also contains the fixes listed under 0.3.2, which was not released
separately. Apart from the changes below, seats, votes, seat excesses and
indexes are the same as in 0.3.2; only party names and the order of rows differ.

## Changes that may affect existing scripts

* **Party labels.** Simulated parties are called `P01`, `P02`, ... instead of
  random 3-letter codes such as `NJG`. `P01` is the largest party.
  `divisorMethods()` and `LR_Hamilton()` use the same labels, by number of
  votes, when `parties` is not given. `if.parties.null()` returns the new
  labels.
* `simulate_E()$Summary` is a plain data frame. It has the same columns and
  values as before, but prints with more digits.
* The list returned by `sampleElectionData()` has a new last element,
  `Party_Labels`.
* The columns `Votes` (in `Seat_Excess`) and `VotesTotalParty` (in
  `Apportionment`) are of type double instead of integer. The values are the
  same whole numbers. Above about 2.1 billion votes for one party they used to
  be `NA`.
* `plot_Disp2()` no longer draws lines at GHI = 0.05 and 0.10, and the second
  plot of `plot_Disp()` no longer draws one at 0.1. No source supports these
  values as limits.

## New features

* `ordered = FALSE` in `sampleElectionData()`, `simulate_E()`,
  `simulate_Disp()` and `Disp2()`: votes are not sorted within districts, so
  the ranking of parties can differ between districts. The default,
  `ordered = TRUE`, is the former behaviour.
* `seat_bonus()` and `plot_seat_bonus()`: average seat share minus vote share
  of each party, with the 10th to 90th percentile, for one to four simulations.
* `seat_staircase()` and `plot_seat_staircase()`: seats won in one district as
  a party's vote share moves from 0 to 1, for one or more methods.
* `seat_bias_theory()`: theoretical seat biases for D'Hondt, Sainte-Laguë and
  Hamilton/Hare, after Schuster, Pukelsheim, Drton & Draper (2003).
* `citation("disprr")` gives a reference for the package.

## Dependencies

* Removed: `psych`, `truncdist` and `viridis`. Base R and ggplot2 now do the
  same work. The simulated votes are identical for the same seed.


# disprr 0.3.2 (released as part of 0.4.0)

Fixes from an audit against version 0.10.15 of the disprr Shiny app. Without a
country-level threshold, seats, vote shares, seat excesses and all indexes from
`simulate_E()` are the same as in 0.3.1 (except for ties under Hamilton/Hare).

## Changes that can alter results

* **Seat bias with a country-level threshold.** `simulate_Disp()` treated
  parties below the threshold as if they had received no votes, so the seat
  excesses in `sb_bw`, `ese`, `ese2` and `ese_mean`, and the plots of
  `plot_Disp()`, were wrong. They now use the votes cast. The indexes were not
  affected. The `Votes` and `VoteShare` columns of `simulate_E()$Apportionment`
  change in the same way.
* **Both thresholds set.** A country-level threshold above 0 now replaces the
  district-level one. Until now the country-level one was ignored without a
  message.
* **District magnitude in `Disp2()`.** With several districts the column `DM`
  held total seats. It now holds seats per district (`TS / nd`), and a new
  column `TS` holds total seats. The fitted decay models use `DM`, so their
  `alpha` changes when `nd > 1`. Axis and legend labels of `plot_Disp()` and
  `plot_Disp2()` follow the same definition.
* **Ties under Hamilton/Hare.** Equal remainders now go to the party with more
  votes, as in `divisorMethods()`. Until now the order of the input decided.

## Plots

* `plot_Disp()`: the default reference line is 0. The former default lines
  (5/12, -1/12, -4/12) hold only for d'Hondt with three parties (Schuster et
  al., 2003); pass them through `tse` when they apply.
* `plot_Disp2()`: draws every method in the data by default. Until now methods
  outside a fixed list of four were left out without a message. Labels that
  are not in the data now give a warning or an error.
* The deprecated `fatten` argument of ggplot2 is no longer used with
  ggplot2 4.0.0 or later.

## Error messages and input checks

* Readable messages for: missing votes, no votes at all, a number of seats
  that is not whole (2.7 was cut to 2), a threshold given as text, missing
  distribution parameters, fewer seats than districts, and simulated districts
  without votes.
* A district that receives no seats (possible when seats are shared among
  districts with Hamilton/Hare) no longer stops the simulation. Nobody is
  elected there, and `SeatShare` is `NA`.
* `sampleElectionData()` and `simulate_E()` need at least two parties.

## Other changes

* The column `SE2_i_pp` is removed from `Seat_Excess`: it was an exact copy of
  `SE2_i`.
* Simulation functions no longer change the user's random number stream.
* New help page `?disprr`.

## Documentation corrected

* The 1.4 divisor is no longer described as "used in Scandinavian countries",
  and the 1.5 variant no longer carries a country name.
* Taagepera-Allik rule: each next party takes a growing fraction of the
  remaining share, not "the same fractional bite". The help pages now also say
  that sorting votes by size moves the simulated averages away from the rule.
* Statements without a source removed ("realistic party systems", district
  magnitude as "the single strongest driver").
* Balinski & Young (2001) removed from the vignette, where it was not cited.

## Testing

* New tests for each fix, and first tests for `simulate_Disp()`, `Disp2()`,
  `plot_Disp()` and `plot_Disp2()`.


# disprr 0.3.1

## Minor improvements

* Country-level vote shares are now carried at full precision throughout
  `simulate_E()` (previously rounded to 4 decimals at source, which could
  perturb the 4th significant digit of LHI / GHI / SLI). Display columns in
  `Seat_Excess` are still rounded to 3 significant figures.
* `simulate_E()` gains sensible defaults: `threshold = 0`,
  `threshold_country = 0`, `formula_dist = "hh"`, and `NULL` defaults for the
  distribution parameters `mean`, `sd`, `rate`, `max` -- so Dirichlet
  simulations no longer require dummy log-normal arguments.
* `simulate_E()` now returns `Seat_Excess` and `Disproportionality_per_elec`
  rows in natural election order (`e1, e2, ..., e50`) instead of the
  lexicographic order (`e1, e10, ..., e5, e50, e6, ..., e9`) inherited from
  base R's `aggregate` / `merge` / `split` on string keys. Numerical
  values are unaffected. Brings `simulate_E()` in line with `Disp2()$summary`,
  which already applied the same fix.
* Resolved both remaining `R CMD check` NOTES: removed a stray MIT-template
  `LICENSE` file (the package is GPL (>= 3); `LICENSE.md` is retained) and
  declared ggplot2 aesthetic variables via `utils::globalVariables()`
  (plus `stats::runif`). `R CMD check` is now fully clean
  (0 errors, 0 warnings, 0 notes).
* Refreshed `README.md` and the GitHub Pages `index.md`: documented the new
  distribution models, switched installation advice to `pak` /
  `remotes::install_github(..., build_vignettes = TRUE)`, updated the
  citation.

## Testing

* Added regression tests (`tests/testthat/test-shutout.R`) protecting the
  shut-out-party retention property: every election carries exactly one
  `Seat_Excess` row per party; a party with votes but zero seats appears
  with `SeatShare = 0` and `RSE2_i = -1`; and LHI matches a direct
  recomputation over **all** parties from the raw `Seats` / `Votes`
  columns. This protects against the under-count pattern observed in the
  `disprr` shiny app's v0.10.5 — a `table()`-based seat tally that dropped
  shut-out parties (mean LHI under-counted by up to ~38% in simulated
  high-district-count configurations). The package uses
  `tabulate(winners, nbins = length(parties))` in `divisorMethods()` and is
  unaffected; the tests make any refactor away from that pattern fail
  loudly.
* Added a regression test (`tests/testthat/test-roworder.R`) for the
  natural election row order of `simulate_E()` outputs.


# disprr 0.3.0

## New features

* Two new vote-distribution options are available in `sampleElectionData()`,
  `simulate_E()`, `simulate_Disp()`, and `Disp2()`:

    * `dist = "dirichlet"` -- asymmetric Dirichlet with concentration
      \eqn{\alpha = \phi \mu}, where \eqn{\mu} is the Taagepera-Allik
      expected-share vector. Produces realistic party-system structures
      following the calibration approach of Cohen & Hanretty (2024).
    * `dist = "uniform_simplex"` -- symmetric Dirichlet (all concentration
      parameters equal to 1), the Pukelsheim benchmark from the analytical
      apportionment literature.

  Two new arguments accompany them: `phi` (precision for the calibrated
  Dirichlet, default 20) and `votes_per_district` (total electorate used to
  convert simulated vote shares into integer counts, default 1e5).

* New exported function `taagepera_allik(l)` returning the
  Taagepera-Allik expected vote-share vector for `l` parties.

## Dependencies

* No new dependencies (`gtools::rdirichlet`, used by the Dirichlet path, was
  already imported via `gtools`).

## References

* Cohen, D. & Hanretty, C. (2024). Simulating Party Shares. *Political
  Analysis*, 32(1), 140--147.
* Schuster, K., Pukelsheim, F., Drton, M. & Draper, N. R. (2003).
  Seat biases of apportionment methods for proportional representation.
  *Electoral Studies*, 22(4), 651--676.
* Taagepera, R. & Allik, M. (2006). Seat Share Distribution of Parties:
  Models and Empirical Patterns. *Electoral Studies*, 25(4), 696--713.


# disprr 0.2.0

## New features

* Added a "Getting started with disprr" vignette (`vignette("disprr")`): a
  user guide covering seat apportionment, election simulation, and the
  disproportionality indexes.

## Bug fixes

* **Huntington-Hill / Adams tie-breaking**: these methods use a first divisor
  of 0, giving every party with positive votes an infinite first quotient.
  Ties among those infinite quotients are now broken in favour of the party
  with more votes. Previously they were broken by input order, so when seats
  were scarcer than parties the seats could go to arbitrary (or, inside the
  simulation, the smallest) parties.
* **`Disp2()` no longer aborts** when the NLS fit converges for some methods
  but fails for others. The `GHI_predicted` column is now always present
  (filled with `NA` on failure), keeping the per-method results
  `rbind`-compatible.
* `Disp2()` now accepts all eleven divisor-method codes (previously `"wb"`,
  `"jef"`, and `"hb"` triggered a "subscript out of bounds" error); an
  unknown code now raises an informative error.
* `simulate_Disp()` no longer produces `.x` / `.y` suffixed duplicate
  columns in its `sb_bw` output.
* `LR_Hamilton()$Seats` is now an integer vector, matching
  `divisorMethods()$Seats`.

## Methodological changes

* Aggregate disproportionality indexes (Gallagher, Loosemore-Hanby,
  Sainte-Laguë, ENPP) are now computed from full-precision vote and seat
  shares instead of values pre-rounded to three significant figures, so
  rounding error is no longer propagated into the indexes.
* `RSE2_i`, `meanRSE2`, and the Sainte-Laguë index now guard against
  division by zero for parties with a zero vote (or zero ideal) share;
  `RSE2_i` is reported as `NA` in that case rather than `Inf`/`NaN`.

## Other changes

* The country-level threshold (`.countryThreshold`) now excludes parties
  *strictly below* the threshold, matching the district-level convention in
  `divisorMethods()` and `LR_Hamilton()`. A party exactly at the threshold
  is retained.
* Removed unused `...` arguments from all exported functions, resolving the
  "Undocumented arguments" `R CMD check` warning.
* Removed dead code: the unused `p1` plot in `plot_Disp()`, the unused
  `distTS` aggregation in `simulate_E()`, and the unused `.method_label()`
  helper.


# disprr 0.1.0

## Major changes

* **Architecture overhaul**: eliminated `dplyr` and `data.table` dependencies;
  all internal code now uses base R (`merge`, `split`/`lapply`,
  `do.call(rbind, ...)`).
* **Input validation**: `divisorMethods()` and `LR_Hamilton()` now check for
  negative votes, invalid thresholds, mismatched vector lengths, and zero-seat
  requests, with informative error messages.
* **Massive deduplication**:
    - `.ProportionalRepresentation()`: collapsed 4 near-identical code blocks
      into a single flow (~230 lines reduced to ~50).
    - `Disp2()`: collapsed 8 copy-pasted loops (~400 lines) into a single
      parameterized loop (~50 lines). Added a `methods` parameter so users
      can choose which apportionment methods to simulate.
* **`Disp2()` new `methods` parameter**: users can now select a subset of
  methods to compare (default: all 8). Previously all methods were always run.
* **`plot_Disp2()` new `vlines` parameter**: replaces hardcoded vertical
  reference lines; set to `NULL` by default.
* **NLS robustness**: `Disp2()` wraps NLS model fitting in `tryCatch`, so
  convergence failures issue a warning instead of stopping the simulation.

## Bug fixes

* Fixed `.countryThreshold()` using `ifelse()` with assignment as side-effect,
  which could silently fail under certain conditions.
* Fixed `if.parties.null()` polluting the global random seed; it now saves and
  restores `.Random.seed` on exit.
* Fixed typo "Hungtinton-Hill" in method name string.

## Documentation

* Comprehensive roxygen2 documentation for all exported and internal functions.
* Documented mathematical equivalences between methods: Jefferson = D'Hondt =
  Hagenbach-Bischoff; Webster = Sainte-Lague.
* Working `@examples` sections for `divisorMethods()` and `LR_Hamilton()`.

## Testing

* Added a `testthat` test suite (70 tests) covering:
    - Known-answer verification for all 11 divisor methods and Hamilton-Hare.
    - Mathematical equivalence tests (jef = dh = hb, wb = sl).
    - Input validation and error handling.
    - Electoral threshold behavior.
    - Edge cases (single party, ties, zero-vote parties).

## Deprecated ggplot2 usage

* Replaced `fun.y` with `fun` in `stat_summary()`.
* Replaced `size` with `linewidth` in line-based geoms.

## Dependencies

* Removed: `dplyr`, `data.table`, `ggthemes`.
* Minimum R version raised to 4.1.0 (from 3.1.0).


# disprr 0.0.4

* Initial development version (research code).
