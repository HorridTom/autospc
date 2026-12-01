# Evaluate code that sets shift_rule_threshold to a length other than the rule
# set's shift length, leaving out the warning that says so
ignoring_shift_rule_mismatch <- function(code) {
  return(withCallingHandlers(
    code,
    autospc_shift_rule_mismatch_warning = function(warning) {
      invokeRestart("muffleWarning")
    }
  ))
}
