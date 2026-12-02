# Run `code` with fake viewers attached to the search path. Names are attached in order, so the
# last one listed sits highest (closest to position 2), as `View()` would find it first.
with_fake_viewers <- function(viewers, code) {
  on.exit(
    for (nm in rev(names(viewers))) {
      if (nm %in% search()) detach(nm, character.only = TRUE)
    },
    add = TRUE
  )
  for (nm in names(viewers)) {
    attach(list(View = viewers[[nm]]), name = nm, warn.conflicts = FALSE)
  }
  force(code)
}

report_viewer <- function(label) {
  function(x, title) list(label = label, nrow = nrow(x), title = title)
}

never_called <- function(x, title) stop("the viewer should not have been called")


test_that(".view_find_viewer() resolves a search path name, position or environment", {
  fake <- report_viewer("fake")

  with_fake_viewers(list("tools:fake" = fake), {
    expect_identical(gnafr:::.view_find_viewer(gnafr::View, "tools:fake"), fake)
    expect_identical(
      gnafr:::.view_find_viewer(gnafr::View, match("tools:fake", search())),
      fake
    )
    expect_identical(
      gnafr:::.view_find_viewer(gnafr::View, as.environment("tools:fake")),
      fake
    )
    # Several references are tried in order.
    expect_identical(
      gnafr:::.view_find_viewer(gnafr::View, c("package:stats", "tools:fake")),
      fake
    )
  })
})

test_that(".view_find_viewer() reports an unresolvable envir and tolerates an empty one", {
  expect_error(
    gnafr:::.view_find_viewer(gnafr::View, "package:not_attached"),
    "Can't resolve `envir = \"package:not_attached\"`",
    fixed = TRUE
  )
  # An environment without a View() falls through to the native grid (a NULL viewer).
  expect_null(gnafr:::.view_find_viewer(gnafr::View, "package:stats"))
})

test_that(".view_find_viewer() never delegates to this package's own wrappers", {
  with_fake_viewers(list("tools:copy" = gnafr::View2), {
    expect_null(gnafr:::.view_find_viewer(gnafr::View, "tools:copy"))
    expect_null(gnafr:::.view_find_viewer(gnafr::View2, "tools:copy"))
  })
})

test_that("View() and View2() delegate to the first viewer on the search path", {
  with_fake_viewers(list("tools:fake" = report_viewer("fake")), {
    expect_identical(
      gnafr::View(mtcars),
      list(label = "fake", nrow = 32L, title = "mtcars")
    )
    expect_identical(
      gnafr::View2(mtcars),
      list(label = "fake", nrow = 32L, title = "mtcars")
    )

    # The title defaults to the deparsed expression, and is used when supplied.
    expect_identical(gnafr::View(head(mtcars, 2))$title, "head(mtcars, 2)")
    expect_identical(gnafr::View(mtcars, "custom")$title, "custom")
    expect_identical(gnafr::View2(mtcars, "custom")$title, "custom")
  })
})

test_that("View(envir = ) bypasses a viewer attached higher up the search path", {
  viewers <- list("tools:lower" = report_viewer("lower"), "tools:upper" = report_viewer("upper"))

  with_fake_viewers(viewers, {
    expect_identical(gnafr::View(mtcars)$label, "upper")
    expect_identical(gnafr::View(mtcars, envir = "tools:lower")$label, "lower")
    expect_identical(gnafr::View(mtcars, envir = "tools:upper")$label, "upper")
    # View2() has no envir argument, so it always takes the topmost viewer.
    expect_identical(gnafr::View2(mtcars)$label, "upper")
  })
})

test_that("View2() takes no envir argument", {
  expect_identical(names(formals(gnafr::View2)), c("x", "title"))
  expect_error(gnafr::View2(mtcars, envir = 2), "unused argument")
})

test_that("the viewer can be suppressed and returns x invisibly", {
  with_fake_viewers(list("tools:fake" = never_called), {
    old <- options(suppress = TRUE)
    on.exit(options(old), add = TRUE)

    expect_message(gnafr::View(mtcars), "suppressed")
    expect_message(gnafr::View2(mtcars), "suppressed")
    expect_identical(suppressMessages(gnafr::View(mtcars)), mtcars)
    expect_identical(suppressMessages(gnafr::View2(mtcars)), mtcars)
    expect_false(withVisible(suppressMessages(gnafr::View(mtcars)))$visible)
  })
})

test_that("an empty x is reported rather than thrown", {
  with_fake_viewers(list("tools:fake" = never_called), {
    expect_message(gnafr::View(data.frame()), "is empty")
    expect_message(gnafr::View2(NULL), "is empty")
    expect_null(suppressMessages(gnafr::View(data.frame())))
    expect_null(suppressMessages(gnafr::View2(NULL)))
  })
})

test_that("update_rstudio_view() is a no-op outside RStudio", {
  skip_if(identical(.Platform$GUI, "RStudio"), "running inside RStudio")
  expect_false(gnafr:::update_rstudio_view())
})

test_that("an object with columns but no rows counts as empty", {
  # length() is the column count for a data frame, so a query that returned
  # nothing used to fall through to the viewer - and error on the native Rgui
  # path with the very message this check replaces.
  expect_true(gnafr:::.view_is_empty(mtcars[0, ]))
  expect_true(gnafr:::.view_is_empty(data.frame()))
  expect_true(gnafr:::.view_is_empty(NULL))
  expect_true(gnafr:::.view_is_empty(character()))
  expect_false(gnafr:::.view_is_empty(mtcars))
  expect_false(gnafr:::.view_is_empty(1:3))

  empty <- mtcars[0, ]
  expect_message(expect_null(View(empty)), "is empty")
  expect_message(expect_null(View2(empty)), "is empty")
})
