test_that("only a clean, full commit hash may publish", {
  expect_true(is_publishable_commit(strrep("a1", 20)))
  expect_false(is_publishable_commit(paste0(strrep("a1", 20), "-dirty")))
  expect_false(is_publishable_commit("unknown"))
  expect_false(is_publishable_commit("a1b2c3d"))
})
