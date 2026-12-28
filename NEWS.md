# rFAMS 0.0.5.9000
* Start of a new version
Improved consistency between the dynamic pool and yield-per-recruit
models, particularly for spawning potential ratio calculations.
Fix static SPR fishing mortality assignments

Changes:
* Updated `dpmBH_func()` to calculate survival correctly during partial-year recruitment to the fishery.
* Extended length-at-age calculations through tmax + 1 to prevent out-of-bounds indexing.
* Revised `wtrans_spr()` to calculate weighted transitional SPR using fractional-age intervals while retaining cohort recruitment weighting.
* Corrected cumulative survival calculations under fished and unfished conditions.
* Fixed fractional-age indexing of female proportions and spawning participation in `static_spr()`.
* Added a self-contained testthat regression test to verify agreement between dynamic pool wtSPR and static SPR under constant conditions.
* Corrected fishing-mortality assignments across length intervals in static SPR calculations.
* Removed redundant age-based fishing-mortality adjustment that caused incorrect mortality assignments through vector recycling.
* Corrected fishing-mortality interval assignments for protected slot limits when recruitmentTL = NULL.
* Revise `wtrans_spr()` to calculate weighted transitional SPR using cohort-specific initial abundance at age 0.
* Include age-0 natural and fishing mortality in cohort survival calculations while excluding age-0 reproductive output.
* Calculate survival at the beginning of each fractional-age interval using lagged cumulative survival.
* Correct `wtSPR` assignment in `dpmBH_MinLL()` and remove the unnecessary leading zero to ensure output length matches the annual summary data.
* Corrected static SPR survival calculations to use beginning-of-interval survival, aligning the static and weighted transitional SPR estimates with FAMS equation 5:6.

Testing:

* Updated or added tests for static SPR calculations and protected slot-limit scenarios.
* Under constant recruitment (100 fish/year), conditional fishing
  mortality (0.33), conditional natural mortality (0.18), and a
  355.6-mm minimum length limit, both methods produce SPR = 0.07509183.

Improve validation for simulation years and recruitment parameters

* Require a minimum of three simulation years in iChecksimyears() to prevent invalid indexing in dynamic pool simulations.
* Add iErrLE() helper to validate values that must be greater than or equal to a specified threshold.
* Validate avgFreq in the StrYC_randInt recruitment method to require values greater than or equal to 1, preventing invalid binomial probabilities.
* Add stock–recruitment parameter validation through iCheckSRparam(), including checks for numeric, finite, and biologically valid parameter values.
* Add tests for simulation-year limits, recruitment frequency boundaries, and stock–recruitment parameter validation.


# rFAMS 0.0.5
* Fixed critical bug in weighted transitional SPR calculations
* Added article describing SPR calculations

# rFAMS 0.0.4
* Changed output of yprBH_SlotLL() from trOver to trAbove and from cfOver to cfAbove.
* Added static spawning potential ratio (SPR) to yield per recruit model and weighted SPR to dynamic pool model
* Modified dynamic pool model to allow stock recruitment model and user supplied vector of recruitment. New arguments added: `recruitment_type`=c("vector","stockrecruit"),`stockrecruit`=c("Ricker","BevertonHolt","Shepherd"), and rec is now `recv` to represent the vector of recruitment.
* Updated contact email to rfams.package@gmail.com.

# rFAMS 0.0.3
* Removed `yprBH_MinLL_fixed()` and `yprBH_Min_var()`, and replaced with a single function `ypr_BH_MinLL()`. The new function will allow for single or multiple minimum length limits with the same function.
* Modified `ypr_BH_MinLL()` to require vector input for minLL, cf, and cm. Instead of asking users to supply min, max, and increment for each, the user now supplies a single or multiple values in a vector. The vector can be of any sequence.
* Modified `ypr_BH_SlotLL()` to require vector input for cm. Instead of asking users to supply min, max, and increment for each, the user now supplies a single or multiple values in a vector. The vector can be of any sequence.
* Renamed `dpmBH_MinLL_fixed()` to `dpmBH_MinLL()` for consistent function names.
* `iCheckCondMort()`: Added. Currently only used in `showMorts()`. However, I think that this is more general than some other functions and, thus, could replace `iCheckcf()`, `iCheckcm()`, `iCheckcfVect()`, `iCheckcmVect()`, and possibly a few others.
* `iErrGT()`: Modified to allow for checks on a vector rather than just a single value, which it still works for.
* `iErrLT()`: Modified to allow for checks on a vector rather than just a single value, which it still works for.
* `seeMorts()`: Added.
* Internal checks have been expanded to cover more user inputs and provide better warnings.
* `_func()` have are no longer "exported". They remain in the package but a help document is not created for them. These functions are not intended to be directly interacted with by the user.

# rFAMS 0.0.2
* Addressed comments in DESCRIPTION file from CRAN reviewer.

# rFAMS 0.0.1

## Thank you to our contributors to Version 0.0.1!
* @jcdoll79
* @madelinelewis230
* @hiaboehm
* @droglenc
