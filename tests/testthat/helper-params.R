# Overrides chosen wc_params() entries for the calling scope (a test, or a
# whole file when called at its top level). Fixtures that predate a parameter,
# e.g. hand-computed baselines over one or two normal years, use this to keep
# their arithmetic readable; the parameter's own default is tested directly.
local_wc_params <- function(..., .env = parent.frame()) {
  real <- weatherchains:::wc_params
  overrides <- list(...)
  testthat::local_mocked_bindings(
    wc_params = function() utils::modifyList(real(), overrides), .env = .env)
}
