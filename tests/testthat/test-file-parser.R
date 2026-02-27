library(testthat)
source("../../R/utils_file_parser.R")

# ---- Frontmatter detection ---------------------------------------------------

test_that("detects YAML frontmatter when present", {
  content <- "---\nname: my-skill\n---\nBody text here."
  result  <- parse_md_file(content)
  expect_true(result$has_frontmatter)
  expect_equal(result$name, "my-skill")
  expect_equal(result$body, "Body text here.")
})

test_that("returns has_frontmatter=FALSE when no --- delimiters", {
  content <- "# Just a heading\n\nSome content."
  result  <- parse_md_file(content)
  expect_false(result$has_frontmatter)
  expect_null(result$frontmatter)
  expect_equal(result$name, "")
})

test_that("returns parse_error when YAML is malformed", {
  content <- "---\nkey: [unclosed\n---\nBody."
  result  <- parse_md_file(content)
  expect_true(result$has_frontmatter)
  expect_true(nzchar(result$parse_error))
})

test_that("body excludes frontmatter block", {
  content <- "---\nname: test\n---\n\nActual body content here."
  result  <- parse_md_file(content)
  expect_false(grepl("name:", result$body))
  expect_true(grepl("Actual body", result$body))
})

# ---- Type detection ----------------------------------------------------------

test_that("detects SKILL from filename", {
  result <- parse_md_file("---\nname: x\n---\nbody", filename = "my-skill.md")
  expect_equal(result$file_type, "SKILL")
})

test_that("detects CONTEXT from filename", {
  result <- parse_md_file("---\nname: x\n---\nbody", filename = "project-context.md")
  expect_equal(result$file_type, "CONTEXT")
})

test_that("detects AGENT from filename", {
  result <- parse_md_file("---\nname: x\n---\nbody", filename = "my-agent.md")
  expect_equal(result$file_type, "AGENT")
})

test_that("frontmatter type: field overrides filename hint", {
  content <- "---\nname: x\ntype: AGENT\n---\nbody"
  result  <- parse_md_file(content, filename = "my-skill.md")
  expect_equal(result$file_type, "AGENT")
})

test_that("detects SKILL from tools: in frontmatter when no filename hint", {
  content <- "---\nname: x\ntools:\n  - git\n---\nbody"
  result  <- parse_md_file(content, filename = "somefile.md")
  expect_equal(result$file_type, "SKILL")
})

test_that("detects AGENT from model: in frontmatter when no filename hint", {
  content <- "---\nname: x\nmodel: claude-opus-4-6\n---\nbody"
  result  <- parse_md_file(content, filename = "somefile.md")
  expect_equal(result$file_type, "AGENT")
})

test_that("returns UNKNOWN when no type signals", {
  content <- "---\nname: x\n---\nbody"
  result  <- parse_md_file(content, filename = "somefile.md")
  expect_equal(result$file_type, "UNKNOWN")
})

# ---- Tools extraction --------------------------------------------------------

test_that("extracts tools list from frontmatter", {
  content <- "---\nname: x\ntools:\n  - bash\n  - git\n---\nbody"
  result  <- parse_md_file(content)
  expect_equal(result$tools, c("bash", "git"))
})

test_that("returns empty tools vector when no tools: field", {
  content <- "---\nname: x\n---\nbody"
  result  <- parse_md_file(content)
  expect_equal(result$tools, character(0))
})

# ---- Windows line endings ----------------------------------------------------

test_that("handles CRLF line endings", {
  content <- "---\r\nname: my-skill\r\n---\r\nBody text."
  result  <- parse_md_file(content)
  expect_true(result$has_frontmatter)
  expect_equal(result$name, "my-skill")
})
