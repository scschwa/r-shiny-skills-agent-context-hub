library(testthat)
source("../../R/utils_file_parser.R")
source("../../R/utils_structure_validator.R")

# Helper: parse and validate in one step
pv <- function(content, file_type = "SKILL") {
  parsed <- parse_md_file(content)
  validate_structure(parsed, file_type)
}

# ---- Perfect file scores 50 -------------------------------------------------

test_that("perfect SKILL file scores 50", {
  content <- paste(
    "---",
    "name: my-skill",
    "description: This skill does something genuinely useful for git.",
    "tools:",
    "  - bash",
    "  - git",
    "---",
    "",
    "## Instructions",
    "Run git status and summarise the changes in a concise bullet-point list.",
    sep = "\n"
  )
  result <- pv(content, "SKILL")
  expect_equal(result$structure_score, 50L)
  expect_length(result$issues, 0)
})

test_that("perfect AGENT file scores 50", {
  content <- paste(
    "---",
    "name: my-agent",
    "description: An agent that reviews pull requests thoroughly.",
    "model: claude-opus-4-6",
    "---",
    "",
    "You are a code review agent. Analyse the diff and leave constructive feedback.",
    sep = "\n"
  )
  result <- pv(content, "AGENT")
  expect_equal(result$structure_score, 50L)
})

test_that("perfect CONTEXT file scores 50", {
  content <- paste(
    "---",
    "name: my-context",
    "description: Project context for the payments microservice.",
    "---",
    "",
    "This project is a payments microservice written in Go 1.21.",
    sep = "\n"
  )
  result <- pv(content, "CONTEXT")
  expect_equal(result$structure_score, 50L)
})

# ---- No frontmatter deductions -----------------------------------------------

test_that("no frontmatter deducts 15 + field penalties", {
  content <- "# Just a heading\n\nSome content here with plenty of words."
  result  <- pv(content, "SKILL")
  expect_lt(result$structure_score, 16)
  expect_true(any(grepl("frontmatter", result$issues)))
})

# ---- Missing name ------------------------------------------------------------

test_that("missing name deducts 10 points", {
  content <- "---\ndescription: This is a long enough description for the test.\ntools:\n  - git\n---\nBody with more than fifty characters here."
  result  <- pv(content, "SKILL")
  expect_equal(result$structure_score, 40L)
  expect_true(any(grepl("name:", result$issues)))
})

# ---- Short description -------------------------------------------------------

test_that("description < 20 chars deducts 5 points", {
  content <- "---\nname: test\ndescription: Short\ntools:\n  - git\n---\nBody with more than fifty characters here in this line."
  result  <- pv(content, "SKILL")
  expect_equal(result$structure_score, 45L)
  expect_true(any(grepl("description:", result$warnings)))
})

test_that("missing description deducts 10 points", {
  content <- "---\nname: test\ntools:\n  - git\n---\nBody with more than fifty characters here in this line."
  result  <- pv(content, "SKILL")
  expect_equal(result$structure_score, 40L)
  expect_true(any(grepl("description:", result$issues)))
})

# ---- Missing tools (SKILL) ---------------------------------------------------

test_that("missing tools for SKILL deducts 10 points", {
  content <- "---\nname: test\ndescription: This is a long enough description here.\n---\nBody with more than fifty characters here in this long line."
  result  <- pv(content, "SKILL")
  expect_equal(result$structure_score, 40L)
  expect_true(any(grepl("tools:", result$issues)))
})

test_that("tools not required for CONTEXT", {
  content <- "---\nname: test\ndescription: This is a long enough description here.\n---\nBody with more than fifty characters here in this long line."
  result  <- pv(content, "CONTEXT")
  expect_equal(result$structure_score, 50L)
})

# ---- Missing model (AGENT) ---------------------------------------------------

test_that("missing model for AGENT deducts 10 points", {
  content <- "---\nname: test\ndescription: This is a long enough description here.\n---\nBody with more than fifty characters here in this long line."
  result  <- pv(content, "AGENT")
  expect_equal(result$structure_score, 40L)
  expect_true(any(grepl("model:", result$issues)))
})

# ---- Short body --------------------------------------------------------------

test_that("empty body deducts 15 points", {
  content <- "---\nname: test\ndescription: Long enough description right here now.\ntools:\n  - git\n---\n"
  result  <- pv(content, "SKILL")
  expect_equal(result$structure_score, 35L)
  expect_true(any(grepl("[Bb]ody", result$issues)))
})

test_that("very short body (<=50 chars) deducts 10 points", {
  content <- "---\nname: test\ndescription: Long enough description right here now.\ntools:\n  - git\n---\nShort."
  result  <- pv(content, "SKILL")
  expect_equal(result$structure_score, 40L)
})

# ---- Score clamped at 0 ------------------------------------------------------

test_that("score is never negative", {
  content <- "no frontmatter, no structure at all"
  result  <- pv(content, "SKILL")
  expect_gte(result$structure_score, 0L)
})
