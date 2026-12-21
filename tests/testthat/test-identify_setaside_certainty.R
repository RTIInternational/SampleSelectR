# Pass 1: expected hits for unit 1 are 3 * 60 / 100 = 1.8, so it is set aside.
# Pass 2: unit 2 becomes 2 * 25 / 40 = 1.25, so it is set aside.
# Pass 3: the rest are 1 * 1.5 / 15 = 0.1, so the process stops.
cascade_frame <- data.frame(id = 1:12, mos = c(60, 25, rep(1.5, 10)))

test_that("certainty units are found iteratively without strata", {
  res <- suppressMessages(
    identify_setaside_certainty(cascade_frame, n = 3, mos = "mos")
  )
  expect_equal(res$frame$Certainty, c(TRUE, TRUE, rep(FALSE, 10)))
  expect_equal(res$frame$CertaintyMOS, c(1, 1, rep(1.5, 10)))
  expect_equal(
    res$frame$CertaintyStratum,
    c("Certainty", "Certainty", rep("Noncertainty", 10))
  )
  expect_equal(res$n$CertaintyStratum, c("Noncertainty", "Certainty"))
  expect_equal(res$n$sample_size, c(1, 2))
})

test_that("original columns and row order are kept", {
  res <- suppressMessages(
    identify_setaside_certainty(cascade_frame, n = 3, mos = "mos")
  )
  expect_equal(res$frame$id, cascade_frame$id)
  expect_equal(res$frame$mos, cascade_frame$mos)
  expect_equal(
    names(res$frame),
    c("id", "mos", "Certainty", "CertaintyMOS", "CertaintyStratum")
  )
})

test_that("no certainty stratum when no unit reaches the threshold", {
  frame <- data.frame(id = 1:10, mos = 1:10)
  res <- suppressMessages(identify_setaside_certainty(frame, n = 2, mos = "mos"))
  expect_false(any(res$frame$Certainty))
  expect_equal(res$frame$CertaintyMOS, frame$mos)
  expect_equal(res$n$CertaintyStratum, "Noncertainty")
  expect_equal(res$n$sample_size, 2)
})

test_that("threshold changes which units are set aside", {
  frame <- data.frame(id = 1:10, mos = c(40, 20, rep(5, 8)))
  # expected hits with n = 2: 0.8, 0.4, 0.1, ...
  res1 <- suppressMessages(identify_setaside_certainty(frame, n = 2, mos = "mos"))
  expect_false(any(res1$frame$Certainty))
  res2 <- suppressMessages(
    identify_setaside_certainty(frame, n = 2, mos = "mos", threshold = 0.8)
  )
  expect_equal(which(res2$frame$Certainty), 1L)
  expect_equal(res2$n$sample_size, c(1, 1))
})

test_that("stratified: certainty units from all strata go to one stratum", {
  frame <- data.frame(
    id = 1:24,
    region = rep(c("A", "B"), each = 12),
    mos = c(60, 25, rep(1.5, 10), rep(2, 11), 78)
  )
  sizes <- data.frame(region = c("A", "B"), sample_size = c(3, 2))
  res <- suppressMessages(
    identify_setaside_certainty(frame, n = sizes, mos = "mos", strata = "region")
  )
  # stratum B: 2 * 78 / 100 = 1.56 for unit 24, then 1 * 2 / 22 for the rest
  expect_equal(which(res$frame$Certainty), c(1L, 2L, 24L))
  expect_equal(
    res$frame$CertaintyStratum,
    c("Certainty", "Certainty", rep("A", 10), rep("B", 11), "Certainty")
  )
  expect_equal(res$n$CertaintyStratum, c("A", "B", "Certainty"))
  expect_equal(res$n$sample_size, c(1, 1, 3))
  expect_equal(sum(res$n$sample_size), sum(sizes$sample_size))
})

test_that("stratified: several strata variables are joined in the label", {
  frame <- data.frame(
    id = 1:8,
    r = rep(c("A", "B"), each = 4),
    u = rep(c("x", "y"), 4),
    mos = 1
  )
  sizes <- data.frame(
    r = c("A", "A", "B", "B"),
    u = c("x", "y", "x", "y"),
    sample_size = 1
  )
  res <- suppressMessages(
    identify_setaside_certainty(frame, n = sizes, mos = "mos", strata = c("r", "u"))
  )
  expect_setequal(res$n$CertaintyStratum, c("A_x", "A_y", "B_x", "B_y"))
  expect_equal(res$frame$CertaintyStratum, paste(frame$r, frame$u, sep = "_"))
})

test_that("a stratum made up only of certainty units is dropped from n", {
  frame <- data.frame(
    id = 1:6,
    region = rep(c("A", "B"), each = 3),
    mos = c(5, 5, 5, 1, 2, 3)
  )
  sizes <- data.frame(region = c("A", "B"), sample_size = c(3, 1))
  res <- suppressMessages(
    identify_setaside_certainty(frame, n = sizes, mos = "mos", strata = "region")
  )
  expect_equal(which(res$frame$Certainty), 1:3)
  expect_equal(res$n$CertaintyStratum, c("B", "Certainty"))
  expect_equal(res$n$sample_size, c(1, 3))
})

test_that("output can be passed to select_sample and selects all certainty units", {
  sizes <- data.frame(
    Region = c("Northeast", "Midwest", "South", "West"),
    sample_size = 50
  )
  res <- suppressMessages(
    identify_setaside_certainty(county_2023, n = sizes, mos = "Pop_Tot", strata = "Region")
  )
  expect_true(any(res$frame$Certainty))
  for (method in c("sys_pps", "chromy_pps")) {
    set.seed(8675309)
    samp <- suppressMessages(
      select_sample(
        res$frame,
        method = method,
        n = res$n,
        strata = "CertaintyStratum",
        mos = "CertaintyMOS"
      )
    )
    expect_equal(sum(samp$NumberHits), sum(sizes$sample_size))
    cert <- samp[samp$Certainty, ]
    expect_setequal(cert$GEOID, res$frame$GEOID[res$frame$Certainty])
    expect_true(all(cert$NumberHits == 1))
    expect_true(all(cert$SamplingWeight == 1))
    # no non-certainty unit has expected hits of 1 or more
    expect_true(all(samp$ExpectedHits[!samp$Certainty] < 1))
  }
})

test_that("invalid inputs give errors", {
  frame <- data.frame(id = 1:4, region = c("A", "A", "B", "B"), mos = c(1, 2, 3, 4))
  sizes <- data.frame(region = c("A", "B"), sample_size = c(1, 1))
  quiet <- function(...) suppressMessages(identify_setaside_certainty(...))

  expect_error(quiet(as.list(frame), n = 1, mos = "mos"), "data frame")
  expect_error(quiet(frame, n = 1, mos = "nope"), "no column")
  expect_error(
    quiet(transform(frame, mos = c(0, 1, 2, 3)), n = 1, mos = "mos"),
    "greater than 0"
  )
  expect_error(quiet(frame, n = 1.5, mos = "mos"), "positive integer")
  expect_error(quiet(frame, n = 5, mos = "mos"), "greater than the number of units")
  expect_error(quiet(frame, n = 1, mos = "mos", threshold = 0), "threshold")
  expect_error(quiet(frame, n = 1, mos = "mos", strata = "nope"), "present on the frame")
  expect_error(quiet(frame, n = 1, mos = "mos", strata = "region"), "must be a data frame")
  expect_error(
    quiet(frame, n = sizes[1, ], mos = "mos", strata = "region"),
    "must match exactly"
  )
  expect_error(
    quiet(frame, n = sizes[c(1, 1, 2), ], mos = "mos", strata = "region"),
    "repeated strata"
  )
  expect_error(
    quiet(transform(frame, Certainty = 1), n = 1, mos = "mos"),
    "already has a column"
  )
  expect_error(
    quiet(
      transform(frame, region = c("Certainty", "Certainty", "B", "B")),
      n = data.frame(region = c("Certainty", "B"), sample_size = 1),
      mos = "mos", strata = "region"
    ),
    "label for certainty units"
  )
  # threshold below 1 can set aside more units than the sample size
  expect_error(
    quiet(data.frame(mos = c(1, 1)), n = 1, mos = "mos", threshold = 0.5),
    "Use a larger `threshold`"
  )
})

test_that("new column names and certainty label can be changed", {
  res <- suppressMessages(
    identify_setaside_certainty(
      cascade_frame,
      n = 3, mos = "mos",
      certainty_label = "Take all",
      flag_var = "is_cert", mos_var = "mos2", strata_var = "stratum2"
    )
  )
  expect_equal(
    names(res$frame),
    c("id", "mos", "is_cert", "mos2", "stratum2")
  )
  expect_equal(res$frame$is_cert, c(TRUE, TRUE, rep(FALSE, 10)))
  expect_equal(res$frame$mos2, c(1, 1, rep(1.5, 10)))
  expect_equal(names(res$n), c("stratum2", "sample_size"))
  expect_equal(res$n$stratum2, c("Noncertainty", "Take all"))
})

test_that("custom names avoid clashes with existing columns and strata", {
  frame <- data.frame(
    id = 1:4,
    Certainty = c("Certainty", "Certainty", "B", "B"),
    mos = c(1, 2, 3, 4)
  )
  sizes <- data.frame(Certainty = c("Certainty", "B"), sample_size = 1)
  res <- suppressMessages(
    identify_setaside_certainty(
      frame,
      n = sizes, mos = "mos", strata = "Certainty",
      certainty_label = "Cert", flag_var = "CertFlag"
    )
  )
  expect_true("CertFlag" %in% names(res$frame))
  expect_equal(res$frame$Certainty, frame$Certainty)
})

test_that("invalid names give errors", {
  frame <- data.frame(id = 1:4, mos = c(1, 2, 3, 4))
  quiet <- function(...) suppressMessages(identify_setaside_certainty(...))
  expect_error(quiet(frame, n = 1, mos = "mos", flag_var = ""), "flag_var")
  expect_error(quiet(frame, n = 1, mos = "mos", certainty_label = NA_character_), "certainty_label")
  expect_error(quiet(frame, n = 1, mos = "mos", mos_var = "Certainty"), "must all be different")
  expect_error(quiet(frame, n = 1, mos = "mos", strata_var = "id"), "already has a column")
  expect_error(
    quiet(frame, n = 1, mos = "mos", certainty_label = "Noncertainty"),
    "label for certainty units"
  )
})

test_that("strata values that join to the same label give an error", {
  frame <- data.frame(
    id = 1:4,
    a = c("A_B", "A_B", "A", "A"),
    b = c("C", "C", "B_C", "B_C"),
    mos = 1
  )
  sizes <- data.frame(a = c("A_B", "A"), b = c("C", "B_C"), sample_size = 1)
  expect_error(
    suppressMessages(
      identify_setaside_certainty(frame, n = sizes, mos = "mos", strata = c("a", "b"))
    ),
    "same label for different strata"
  )
})
