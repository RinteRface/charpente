test_that("create_custom_dependency forwards ... to tagList for single entry point", {
  tmp <- tempfile("charpente-test-")
  dir.create(file.path(tmp, "R"), recursive = TRUE)
  old_wd <- setwd(tmp)
  on.exit({
    setwd(old_wd)
    unlink(tmp, recursive = TRUE)
  }, add = TRUE)

  charpente:::create_custom_dependency(
    name = "mypkg",
    version = "0.1.0",
    entry_points = "main.js",
    open = FALSE,
    mode = ".min"
  )

  dep_file <- file.path(tmp, "R", "mypkg-dependencies.R")
  expect_true(file.exists(dep_file))

  dep_lines <- readLines(dep_file)
  expect_true(any(grepl("^#' @param \\.\\.\\.", dep_lines)))

  dep_env <- new.env(parent = asNamespace("htmltools"))
  source(dep_file, local = dep_env)

  expect_identical(names(formals(dep_env$add_mypkg_deps)), c("tag", "..."))

  # Works without additional arguments
  res_default <- dep_env$add_mypkg_deps(htmltools::div())
  expect_s3_class(res_default, "shiny.tag.list")
  expect_identical(
    vapply(htmltools::findDependencies(res_default), function(d) d$name, character(1)),
    "mypkg"
  )

  # Forwards extra HTML dependencies and tags via ...
  extra_dep <- htmltools::htmlDependency(
    name = "extra-dep",
    version = "1.0.0",
    src = c(href = "https://example.com")
  )
  res_extra <- dep_env$add_mypkg_deps(
    htmltools::div(),
    extra_dep,
    htmltools::span("extra")
  )
  expect_identical(
    vapply(htmltools::findDependencies(res_extra), function(d) d$name, character(1)),
    c("mypkg", "extra-dep")
  )
  expect_match(htmltools::renderTags(res_extra)$html, "<span>extra</span>", fixed = TRUE)
})

test_that("create_custom_dependency forwards ... to tagList for multiple entry points", {
  tmp <- tempfile("charpente-test-")
  dir.create(file.path(tmp, "R"), recursive = TRUE)
  old_wd <- setwd(tmp)
  on.exit({
    setwd(old_wd)
    unlink(tmp, recursive = TRUE)
  }, add = TRUE)

  charpente:::create_custom_dependency(
    name = "shinySportsKit",
    version = "0.1.0",
    entry_points = c("./srcjs/sportsswitch.js", "./srcjs/other.js"),
    open = FALSE,
    mode = ".min"
  )

  dep_file <- file.path(tmp, "R", "shinySportsKit-dependencies.R")
  expect_true(file.exists(dep_file))

  dep_env <- new.env(parent = asNamespace("htmltools"))
  source(dep_file, local = dep_env)

  extra_dep <- htmltools::htmlDependency(
    name = "font-awesome",
    version = "6.0.0",
    src = c(href = "https://example.com")
  )

  res_switch <- dep_env$add_sportsswitch_deps(htmltools::div(), extra_dep)
  expect_identical(
    vapply(htmltools::findDependencies(res_switch), function(d) d$name, character(1)),
    c("sportsswitch", "font-awesome")
  )

  res_other <- dep_env$add_other_deps(htmltools::div(), extra_dep)
  expect_identical(
    vapply(htmltools::findDependencies(res_other), function(d) d$name, character(1)),
    c("other", "font-awesome")
  )
})
