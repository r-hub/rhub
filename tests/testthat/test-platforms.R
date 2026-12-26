test_that("get_platforms", {
  # empty cache
  rm(list = ls(the_cache), envir = the_cache)

  withr::local_envvar(
    RHUB_PLATFORMS_URL = http$url("/platforms.json"),
    RHUB_CONTAINERS_URL = http$url("/manifest.json"),
    RHUB_DEPRECATED_URL = http$url("/deprecated.txt")
  )

  plt <- get_platforms()
  plt[[1]] <- gsub("\r\n", "\n", plt[[1]], fixed = TRUE)
  plt[[2]] <- gsub("\r\n", "\n", plt[[2]], fixed = TRUE)
  plt[[3]] <- gsub("\r\n", "\n", plt[[3]], fixed = TRUE)
  expect_snapshot({
    cli::hash_obj_sha1(plt[[1]])
    cli::hash_obj_sha1(plt[[2]])
  })
  expect_true(grepl("clang18", plt[[3]], fixed = TRUE))
})

test_that("rhub_platforms", {
  # empty cache
  rm(list = ls(the_cache), envir = the_cache)

  withr::local_envvar(
    RHUB_PLATFORMS_URL = http$url("/platforms.json"),
    RHUB_CONTAINERS_URL = http$url("/manifest.json"),
    RHUB_DEPRECATED_URL = http$url("/deprecated-empty.txt")
  )

  expect_snapshot({
    rhub_platforms()
  })

  # if a platform refers to a container that does not exit
  # that's an error, but it is not an error here, here we test the printing
  withr::local_envvar(
    RHUB_PLATFORMS_URL = http$url("/platforms2.json"),
    RHUB_CONTAINERS_URL = http$url("/manifest.json"),
    RHUB_DEPRECATED_URL = http$url("/deprecated-empty.txt")
  )
  library(pillar)
  expect_snapshot({
    rhub_platforms()[]
  })
})

test_that("format.rhub_platforms", {
  # empty cache
  rm(list = ls(the_cache), envir = the_cache)

  withr::local_envvar(
    RHUB_PLATFORMS_URL = http$url("/platforms.json"),
    RHUB_CONTAINERS_URL = http$url("/manifest.json"),
    RHUB_DEPRECATED_URL = http$url("/deprecated-empty.txt")
  )
  plt <- rhub_platforms()

  # VM with a single R version
  plt$r_version[[1]] <- "R 4.4.0"

  # Container w/o an alias
  plt$aliases[[nrow(plt)]] <- character()
  expect_snapshot({
    print(plt)
  })
})

test_that("summary.rhub_platforms", {
  # empty cache
  rm(list = ls(the_cache), envir = the_cache)

  withr::local_envvar(
    RHUB_PLATFORMS_URL = http$url("/platforms.json"),
    RHUB_CONTAINERS_URL = http$url("/manifest.json"),
    RHUB_DEPRECATED_URL = http$url("/deprecated-empty.txt")
  )
  plt <- rhub_platforms()
  expect_snapshot({
    summary(plt)
  })
})

test_that("select_platforms", {
  # empty cache
  rm(list = ls(the_cache), envir = the_cache)

  # error getting platforms
  withr::local_envvar(
    RHUB_PLATFORMS_URL = http$url("/bad-bad-bad-ooops"),
    RHUB_CONTAINERS_URL = http$url("/manifest.json"),
    RHUB_DEPRECATED_URL = http$url("/deprecated-empty.txt")
  )

  expect_snapshot(error = TRUE, {
    select_platforms()
  })

  withr::local_envvar(
    RHUB_PLATFORMS_URL = http$url("/platforms.json"),
    RHUB_CONTAINERS_URL = http$url("/manifest.json"),
    RHUB_DEPRECATED_URL = http$url("/deprecated-empty.txt")
  )

  # non-interactive sessions need explicit platforms
  withr::local_options(rlib_interactive = FALSE)
  expect_snapshot(error = TRUE, {
    select_platforms()
  })

  # non-interactive mode
  withr::local_options(rlib_interactive = FALSE)
  expect_snapshot({
    select_platforms(c("linux", "clang18"))
  })
  expect_snapshot(error = TRUE, {
    select_platforms(c("linux", "clang18", "thisisnotit"))
  })

  # interactive mode uses readline()
  withr::local_options(rlib_interactive = TRUE)

  mockery::stub(select_platforms, "readline", function(prompt) {
    cat(prompt)
    cat("   1, 3, 9\n")
    "   1, 3, 9"
  })
  expect_snapshot({
    select_platforms()
  })

  mockery::stub(select_platforms, "readline", function(prompt) {
    cat(prompt)
    cat("0\n")
    "0"
  })
  expect_snapshot(error = TRUE, {
    select_platforms()
  })

  mockery::stub(select_platforms, "readline", function(prompt) {
    cat(prompt)
    cat("10000\n")
    "10000"
  })
  expect_snapshot(error = TRUE, {
    select_platforms()
  })
})

test_that("rhub_platforms omits deprecated containers", {
  rm(list = ls(the_cache), envir = the_cache)

  withr::local_envvar(
    RHUB_PLATFORMS_URL = http$url("/platforms.json"),
    RHUB_CONTAINERS_URL = http$url("/manifest.json"),
    RHUB_DEPRECATED_URL = http$url("/deprecated.txt")
  )

  plt <- rhub_platforms()
  deprecated <- c("clang16", "clang17", "clang18", "gcc13", "intel", "ubuntu-gcc12")
  expect_false(any(deprecated %in% plt$name))
  expect_true(all(c("linux", "macos", "macos-arm64", "windows", "ubuntu-clang") %in% plt$name))
  expect_equal(nrow(plt), 14L)

  formatted <- paste(format(plt), collapse = "\n")
  summarized <- paste(format(summary(plt)), collapse = "\n")
  for (name in deprecated) {
    expect_false(grepl(paste0("\\b", name, "\\b"), formatted))
    expect_false(grepl(paste0("\\b", name, "\\b"), summarized))
  }

  withr::local_options(rlib_interactive = FALSE)
  expect_equal(select_platforms(c("linux", "ubuntu-clang")), c("linux", "ubuntu-clang"))
  expect_error(select_platforms("clang18"), "Unknown platform")
})

test_that("parse_deprecated handles comments, blank lines, and CRLF", {
  expect_equal(parse_deprecated(""), character())
  expect_equal(parse_deprecated("\n\r\n"), character())
  expect_equal(
    parse_deprecated("c23\r\n# deprecated\r\n  clang16 \n\nubuntu-gcc12\n"),
    c("c23", "clang16", "ubuntu-gcc12")
  )
})

test_that("deprecated filtering ignores OS VMs and supports full image tags", {
  rm(list = ls(the_cache), envir = the_cache)

  app <- webfakes::new_app()
  app$get("/platforms.json", function(req, res) {
    res$send_file(testthat::test_path("fixtures", "platforms2.json"))
  })
  app$get("/manifest.json", function(req, res) {
    res$send_file(testthat::test_path("fixtures", "manifest.json"))
  })
  app$get("/deprecated.txt", function(req, res) {
    res$send("windows\nghcr.io/r-hub/containers/does-not-exists-oops\n")
  })
  srv <- webfakes::new_app_process(app)
  on.exit(srv$stop(), add = TRUE)

  withr::local_envvar(
    RHUB_PLATFORMS_URL = srv$url("/platforms.json"),
    RHUB_CONTAINERS_URL = srv$url("/manifest.json"),
    RHUB_DEPRECATED_URL = srv$url("/deprecated.txt")
  )

  plt <- rhub_platforms()
  expect_equal(sort(plt$name), c("ubuntu-clang", "windows"))
})
