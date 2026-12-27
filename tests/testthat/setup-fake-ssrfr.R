# See helper-fake-ssrfr.R: sitemapr's ssrfr calls answer from the active
# httr2 mock, and call the real ssrfr when none is active.
testthat::local_mocked_bindings(
  fetch_prepare_hop = bridge_prepare_hop,
  fetch_hop = bridge_fetch,
  fetch_hops = bridge_fetch_hops,
  .package = "sitemapr",
  .env = testthat::teardown_env()
)

# A test that wraps one of these copies it by its bare name, from the
# environment that the tests run in. A parallel worker of testthat (3.3.2)
# makes that environment known to local_mocked_bindings() only after the setup
# files, so the call above leaves the real functions there. This file runs in
# that environment, and in a serial run these lines change nothing.
fetch_prepare_hop <- bridge_prepare_hop
fetch_hop <- bridge_fetch
fetch_hops <- bridge_fetch_hops
