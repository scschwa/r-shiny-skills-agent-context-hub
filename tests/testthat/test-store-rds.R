library(testthat)
library(withr)

# Source utils needed (order matters: utils_store before store_rds)
source("../../R/utils_store.R")
source("../../R/store_rds.R")

# Helper: build a minimal valid record
make_record <- function(name = "test-skill", type = "SKILL", status = "published") {
  list(
    name             = name,
    file_type        = type,
    version          = "1.0.0",
    changelog        = "Initial upload",
    status           = status,
    quality_score    = 85L,
    structure_score  = 45L,
    threat_score     = 40L,
    tags             = "git,bash",
    repo_url         = "https://github.com/example/repo",
    contact_email    = "test@example.com",
    works_with       = "",
    uploaded_by      = "test-user",
    threat_flags     = "[]",
    threat_details   = "{}",
    content          = "---\nname: test-skill\n---\nDo the thing.",
    frontmatter_json = "{\"name\":\"test-skill\"}",
    description      = "A test skill for unit testing."
  )
}

# ---- CRUD round-trip ---------------------------------------------------------

test_that("store_file + get_file round-trips all fields", {
  withr::with_tempdir({
    # Override paths to temp dir
    .env <- environment(rds_init)
    DATA_DIR  <<- "data"
    FILES_DIR <<- file.path("data", "files")
    INDEX_PATH <<- file.path("data", "index.rds")

    rds_init()
    rec    <- make_record()
    rid    <- rds_store_file(rec)
    result <- rds_get_file(rid)

    expect_equal(result$name,      rec$name)
    expect_equal(result$file_type, rec$file_type)
    expect_equal(result$version,   rec$version)
    expect_equal(result$content,   rec$content)
    expect_equal(result$record_id, rid)
  }, clean = TRUE)
})

test_that("list_files returns published records", {
  withr::with_tempdir({
    DATA_DIR   <<- "data"
    FILES_DIR  <<- file.path("data", "files")
    INDEX_PATH <<- file.path("data", "index.rds")

    rds_init()
    rds_store_file(make_record("skill-a", status = "published"))
    rds_store_file(make_record("skill-b", status = "pending"))

    published <- rds_list_files(status = "published")
    expect_equal(nrow(published), 1L)
    expect_equal(published$name, "skill-a")
  }, clean = TRUE)
})

test_that("list_files with include_all returns all statuses", {
  withr::with_tempdir({
    DATA_DIR   <<- "data"
    FILES_DIR  <<- file.path("data", "files")
    INDEX_PATH <<- file.path("data", "index.rds")

    rds_init()
    rds_store_file(make_record("skill-a", status = "published"))
    rds_store_file(make_record("skill-b", status = "pending"))
    rds_store_file(make_record("skill-c", status = "rejected"))

    all_records <- rds_list_files(include_all = TRUE)
    expect_equal(nrow(all_records), 3L)
  }, clean = TRUE)
})

test_that("list_files type filter works", {
  withr::with_tempdir({
    DATA_DIR   <<- "data"
    FILES_DIR  <<- file.path("data", "files")
    INDEX_PATH <<- file.path("data", "index.rds")

    rds_init()
    rds_store_file(make_record("skill-a", type = "SKILL",   status = "published"))
    rds_store_file(make_record("ctx-b",   type = "CONTEXT", status = "published"))

    skills <- rds_list_files(type = "SKILL")
    expect_equal(nrow(skills), 1L)
    expect_equal(skills$file_type, "SKILL")
  }, clean = TRUE)
})

test_that("update_file modifies specified fields only", {
  withr::with_tempdir({
    DATA_DIR   <<- "data"
    FILES_DIR  <<- file.path("data", "files")
    INDEX_PATH <<- file.path("data", "index.rds")

    rds_init()
    rid    <- rds_store_file(make_record(status = "pending"))
    rds_update_file(rid, list(status = "published"))
    result <- rds_get_file(rid)

    expect_equal(result$status,  "published")
    expect_equal(result$version, "1.0.0")  # unchanged
  }, clean = TRUE)
})

test_that("delete_file sets status to deleted", {
  withr::with_tempdir({
    DATA_DIR   <<- "data"
    FILES_DIR  <<- file.path("data", "files")
    INDEX_PATH <<- file.path("data", "index.rds")

    rds_init()
    rid    <- rds_store_file(make_record())
    rds_delete_file(rid)
    result <- rds_get_file(rid)

    expect_equal(result$status, "deleted")
  }, clean = TRUE)
})

test_that("index stays consistent after multiple stores", {
  withr::with_tempdir({
    DATA_DIR   <<- "data"
    FILES_DIR  <<- file.path("data", "files")
    INDEX_PATH <<- file.path("data", "index.rds")

    rds_init()
    for (i in seq_len(5)) {
      rds_store_file(make_record(paste0("skill-", i), status = "published"))
    }
    idx <- rds_list_files(status = "published")
    expect_equal(nrow(idx), 5L)
    expect_equal(length(unique(idx$record_id)), 5L)
  }, clean = TRUE)
})
