# See helper-fake-ssrfr.R: sitemapr's two ssrfr calls answer from the active
# httr2 mock, and call the real ssrfr when none is active.
testthat::local_mocked_bindings(
  fetch_prepare_hop = bridge_prepare_hop,
  fetch_hop = bridge_fetch,
  .package = "sitemapr",
  .env = testthat::teardown_env()
)
