library(testthat)
library(withr)
source("../../R/utils_auth.R")

# ---- Local dev (no CONNECT_SERVER) ------------------------------------------

test_that("is_admin returns TRUE when no CONNECT_SERVER env var", {
  withr::with_envvar(list(CONNECT_SERVER = ""), {
    expect_true(is_admin("alice"))
    expect_true(is_admin("q2uscs"))
    expect_true(is_admin("local-dev"))
  })
})

# ---- On Connect (CONNECT_SERVER set) ----------------------------------------

test_that("is_admin returns TRUE only for q2uscs on Connect", {
  withr::with_envvar(list(CONNECT_SERVER = "https://connect.example.com"), {
    expect_true(is_admin("q2uscs"))
  })
})

test_that("is_admin returns FALSE for other users on Connect", {
  withr::with_envvar(list(CONNECT_SERVER = "https://connect.example.com"), {
    expect_false(is_admin("alice"))
    expect_false(is_admin("bob"))
    expect_false(is_admin("local-dev"))
    expect_false(is_admin(""))
  })
})

# ---- display_user ------------------------------------------------------------

test_that("display_user returns 'Local Dev' for local-dev", {
  expect_equal(display_user("local-dev"), "Local Dev")
})

test_that("display_user returns username as-is for Connect users", {
  expect_equal(display_user("alice"), "alice")
})
