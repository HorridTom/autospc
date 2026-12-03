# Each warning about the data is given once in a call of autospc() or
# facet_stages(), however many charts raise it

warning_messages <- function(expr) {
  messages <- character()

  withCallingHandlers(
    expr,
    warning = function(condition) {
      messages <<- c(messages, conditionMessage(condition))
      invokeRestart("muffleWarning")
    }
  )

  return(messages)
}


test_that("warn_once() lets a repeated warning through once", {
  once <- warn_once()

  messages <- warning_messages({
    once(warning("first"))
    once(warning("second"))
    once(warning("first"))
  })

  expect_identical(messages, c("first", "second"))
})


test_that("warn_once() remembers across calls of the same function only", {
  once <- warn_once()
  other <- warn_once()

  messages <- warning_messages({
    once(warning("same"))
    once(warning("same"))
    other(warning("same"))
  })

  expect_identical(messages, c("same", "same"))
})


test_that("warn_once() returns the value and keeps the warning's class", {
  once <- warn_once()

  expect_identical(once(1 + 1), 2)
  expect_warning(
    once(rlang::warn("classed", class = "autospc_test_warning")),
    class = "autospc_test_warning"
  )
})


test_that("a pair's rounding warning on n is given once", {
  set.seed(1)
  data <- data.frame(
    x = 1:40, y = stats::rnorm(40, 10), n = 5.2, s = stats::runif(40, 1, 2)
  )

  messages <- warning_messages(
    autospc(data, chart_type = "XbarS", plot_chart = FALSE)
  )

  expect_identical(sum(grepl("non-zero fractional part", messages)), 1L)
})


test_that("a pair's warning about large subgroups is given once", {
  set.seed(2)
  data <- data.frame(x = rep(1:30, each = 12), y = stats::rnorm(360))

  messages <- warning_messages(
    autospc(data, chart_type = "XbarR", plot_chart = FALSE)
  )

  expect_identical(sum(grepl("up to 10 measurements", messages)), 1L)
})


test_that("facet_stages() gives the warning about large subgroups once", {
  set.seed(2)
  data <- data.frame(x = rep(1:30, each = 12), y = stats::rnorm(360))

  messages <- warning_messages(facet_stages(data,
    split_at = c(21L, 25L, 30L), chart_type = "XbarR", plot_chart = FALSE
  ))

  expect_identical(sum(grepl("up to 10 measurements", messages)), 1L)
})


test_that("different warnings in one call are all given", {
  set.seed(3)
  data <- data.frame(x = 1:30, y = stats::rpois(30, 5) + 0.3)

  messages <- warning_messages(facet_stages(data,
    split_at = c(10L, 30L), chart_type = "C", plot_chart = FALSE
  ))

  expect_true(any(grepl("Stage 1 has fewer than the minimum", messages)))
  expect_true(any(grepl("non-zero fractional part", messages)))
})


test_that("a pair warns once if the annotation packages are missing", {
  # Where ggrepel and ggpp are both installed there is nothing to warn about
  installed <- rlang::is_installed("ggrepel") && rlang::is_installed("ggpp")

  data <- data.frame(x = 1:30, y = stats::rnorm(30))

  messages <- warning_messages(autospc(data, chart_type = "XMR"))

  expect_identical(
    sum(grepl("ggrepel and ggpp are required", messages)),
    if (installed) 0L else 1L
  )
})
