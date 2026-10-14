# Creates the fitted models used in the tests. Fitting a model requires
# compiling Stan code, which is slow and depends on a working Stan toolchain, so
# the fitted models are saved and loaded in the tests instead.
#
# Re-run this script from the package root when the fixtures need updating
# (e.g., after a change to measr's model objects).

# measr ------------------------------------------------------------------------
measr_spec <- measr::dcm_specify(
  qmatrix = dcmdata::pie_ft_qmatrix,
  identifier = "task"
)
measr_model <- measr::dcm_estimate(
  dcm_spec = measr_spec,
  data = dcmdata::pie_ft_data,
  identifier = "student",
  method = "optim",
  seed = 63277,
  file = here::here("tests", "testthat", "fixtures", "measr-pie-ft")
)
measr_model <- measr::add_respondent_estimates(measr_model)
