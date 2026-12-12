# tweenr (development version)

* Look up optional `.id` and `.frame` columns by exact name. This avoids
  partial matches in data frames and missing-column warnings in tibbles.

# tweenr 2.0.3

* Fix coercion bug from the switch to vctrs
* At `tween_at_t()` for interpolating a full data frame at multiple locations

# tweenr 2.0.2

* Fixed a recycling bug in `tween_state()`

# tweenr 2.0.1

* Fix bug in logical state interpolation due to wrong argument order passing

# tweenr 2.0.0

* Added generator versions of `at`, `along`, `event`, `components`, and `state` 
  tweens that output a single frame at a time at any fractional time point
* Allow lambda-style functions in `enter`/`exit`
  
# tweenr 1.0.2

* Added a `NEWS.md` file to track changes to the package.
* Fixed numerous small bugs
