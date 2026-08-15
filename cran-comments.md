# CRAN submission comments — magentabook 0.1.1

## Reason for this submission

This is an update to magentabook 0.1.0, currently on CRAN. It aligns the
package with the May 2026 republication of the HM Treasury Magenta Book,
the guidance document the package encodes.

* Every `@references` block now cites the 2026 edition, with pointers to
  the relevant chapter in the main book and the relevant section of
  Annex A (Analytical methods for use within an evaluation).
* `DESCRIPTION`, the package-level documentation, and `inst/CITATION`
  updated to the 2026 edition.
* README updated: alignment banner, current-edition line, and Source
  documents section pointing at the main Magenta Book, Annex A, and the
  Test and Learn annex.
* Guidance vintage refreshed in `inst/extdata/data_versions.csv`,
  rebuilt from `data-raw/data_versions.R`.

No API changes. Coverage of genuinely new 2026 content (the Test and
Learn annex, the value-for-money expansion, place-based evaluation, AI
in evaluation, and research transparency / TIGER) is planned for
subsequent releases rather than claimed here.

## R CMD check results

0 errors | 0 warnings | 0 notes (CRAN default settings, R 4.5.2, macOS).

## Downstream dependencies

None on CRAN.
