
# --- Example Usage from Docstring ---
# Create some dummy data
set.seed(123)
mc_items_fast <- data.frame(
  firstscale.1 = sample(1:5, 20, replace = TRUE),
  firstscale.2 = sample(1:5, 20, replace = TRUE),
  firstscale_3r = sample(1:5, 20, replace = TRUE), # conceptually reversed
  secondscale_1 = sample(1:5, 20, replace = TRUE),
  secondscale_2r = sample(1:5, 20, replace = TRUE), # conceptually reversed
  secondscale_3 = sample(1:5, 20, replace = TRUE),
  unrelated_item = rnorm(20)
)
# Add some NAs to test exclude
mc_items_fast[1, 1:2] <- NA # More than 1/3 NA for firstscale for P1 (2 out of 3)
mc_items_fast[2, 4] <- NA   # Less than 1/3 NA for secondscale for P2 (1 out of 3)

scalenames_fast <- c("firstscale", "secondscale")

# --- Example 1: Providing manual keys (required explicit reversal) ---
manual_keys_fast <- list(
  firstscale = c("firstscale.1", "firstscale.2", "-firstscale_3r"),
  secondscale = c("secondscale_1", "-secondscale_2r", "secondscale_3")
)

# Will use manual keys and reverse specified items
scored_data_manual <- scoreItemsMultiFast(
  scalenames = scalenames_fast,
  dataframe = mc_items_fast,
  manual_keys = manual_keys_fast,
  exclude = TRUE,
  min = 1, max = 5
)

print("--- Results with Manual Keys ---")
print("Scores (Manual Keys, exclude = TRUE):")
print(scored_data_manual$scores)
# Expected: P1 firstscale score = NA due to exclusion
# Expected: other scores calculated with reversals applied
print("Negative Index (Manual Keys):")
print(scored_data_manual$negative_index)
# Expected: firstscale = c(F, F, T), secondscale = c(F, T, F)

# --- Example 2: Omitting manual keys (automatic item finding, NO reversal) ---
# Will issue a warning. Will find items starting firstscale., firstscale_, secondscale., secondscale_
# Will NOT reverse firstscale_3r or secondscale_2r
scored_data_auto <- scoreItemsMultiFast(
  scalenames = scalenames_fast,
  dataframe = mc_items_fast,
  # manual_keys = NULL, # This is the default
  exclude = TRUE
)

print("--- Results with Auto Keys (Default) ---")
print("Scores (Auto Keys, exclude = TRUE):")
print(scored_data_auto$scores) # Scores will differ from above due to no reversal
# Expected: P1 firstscale score = NA due to exclusion (based on 3 items found)
# Expected: other scores calculated with NO reversals
print("Negative Index (Auto Keys):")
print(scored_data_auto$negative_index) # Should be all FALSE for both scales

# Example without excluding participants with too many NAs (using Auto Keys)
scored_data_auto_noexclude <- scoreItemsMultiFast(
  scalenames = scalenames_fast,
  dataframe = mc_items_fast,
  manual_keys = NULL,
  exclude = FALSE
)
print("Scores (Auto Keys, exclude = FALSE):")
print(scored_data_auto_noexclude$scores)
# Expected: P1 firstscale score calculated based on the single non-NA item (firstscale_3r), NOT reversed.


# --- Row alignment ---

align_items <- data.frame(
  a_1 = c(1, 2, 3, 4, 5, 1), a_2 = c(1, 2, 3, 4, 5, 2), a_3 = c(1, NA, 3, 4, 5, 3),
  b_1 = c(5, 4, 3, 2, 1, 2), b_2 = c(5, 4, NA, 2, 1, 3), b_3 = c(5, 4, 3, 2, 1, 4),
  c_1 = c(1, 2, 3, 4, 5, 5), c_2 = c(1, 2, 3, 4, 5, 4), c_3 = c(1, 2, 3, 4, 5, 3)
)
align_keys <- list(
  a = c("a_1", "a_2", "a_3"),
  b = c("b_1", "b_2", "b_3"),
  c = c("c_1", "c_2", "c_3")
)
align_score <- function(data, scales = c("a", "b", "c"), ...) {
  scoreItemsMultiFast(scales, data, manual_keys = align_keys[scales], ...)$scores
}

test_that("scores stay aligned when scales miss items in different rows", {
  # a and b each have one incomplete row, so both used to lose one row silently
  expect_equal(
    align_score(align_items, c("a", "b")),
    data.frame(a = c(1, 2, 3, 4, 5, 2), b = c(5, 4, 3, 2, 1, 3))
  )
  # c is complete, so the number of incomplete rows differs between scales
  expect_equal(align_score(align_items)$c, c(1, 2, 3, 4, 5, 4))
})

test_that("excluded and unanswered rows are NA in place", {
  d <- align_items
  d[4, c("a_1", "a_2")] <- NA
  d[5, c("b_1", "b_2", "b_3")] <- NA
  expected <- data.frame(
    a = c(1, 2, 3, NA, 5, 2), b = c(5, 4, 3, 2, NA, 3), c = c(1, 2, 3, 4, 5, 4)
  )
  scores <- align_score(d)
  expect_equal(scores, expected)
  expect_false(any(vapply(scores, function(x) any(is.nan(x)), logical(1))))
  # without exclusion, the one remaining item is used
  expect_equal(align_score(d, exclude = FALSE)$a[4], 4)
  # sums must not turn missing people into 0
  expect_equal(align_score(d, totals = TRUE)$a[4], NA_real_)
  expect_equal(align_score(d, totals = TRUE)$c, expected$c * 3)
})

test_that("missing = FALSE gives NA for incomplete rows instead of dropping them", {
  expect_equal(
    align_score(align_items, missing = FALSE),
    data.frame(a = c(1, NA, 3, 4, 5, 2), b = c(5, 4, NA, 2, 1, 3), c = c(1, 2, 3, 4, 5, 4))
  )
})

test_that("a single row yields a single score", {
  expect_equal(align_score(align_items[6, ], c("a", "b")),
               data.frame(a = 2, b = 3, row.names = "6"))
  # only one scorable row among several
  d <- align_items
  d[-3, c("a_1", "a_2", "a_3")] <- NA
  expect_equal(align_score(d, "a")$a, c(NA, NA, 3, NA, NA, NA))
})

test_that("reverse-keyed scales with missing items match manual scoring", {
  d <- align_items
  d$a_2 <- 6 - d$a_2
  scores <- scoreItemsMultiFast(
    "a", d, manual_keys = list(a = c("a_1", "-a_2", "a_3")), min = 1, max = 5
  )$scores
  expect_equal(scores$a, c(1, 2, 3, 4, 5, 2))
})

test_that("a scale without any answers is NA with a warning", {
  d <- align_items
  d[c("a_1", "a_2", "a_3")] <- NA_real_
  expect_warning(scores <- align_score(d, c("a", "c")), "No rows with sufficient data")
  expect_equal(scores, data.frame(a = rep(NA_real_, 6), c = c(1, 2, 3, 4, 5, 4)))
})

test_that("tibbles and custom row names are supported", {
  expect_equal(align_score(tibble::as_tibble(align_items))$a, c(1, 2, 3, 4, 5, 2))
  d <- align_items
  row.names(d) <- letters[1:6]
  expect_equal(row.names(align_score(d)), letters[1:6])
})

# --- Shared items ---

test_that("exclusion on one scale does not affect scales sharing its items", {
  d <- data.frame(
    x_1 = c(NA, 2, 3), x_2 = c(NA, 2, 4), x_3 = c(5, 2, 1),
    x_4 = c(4, 1, 2), x_5 = c(4, 2, 3), x_6 = c(4, 3, 1)
  )
  keys <- list(sub = paste0("x_", 1:3), total = paste0("x_", 1:6))
  expected <- data.frame(sub = c(NA, 2, 8 / 3), total = c(17 / 4, 2, 14 / 6))
  # row 1 misses 2 of 3 subscale items, but only 2 of 6 items of the total scale
  expect_equal(scoreItemsMultiFast(c("sub", "total"), d, keys)$scores, expected)
  expect_equal(scoreItemsMultiFast(c("total", "sub"), d, keys)$scores, expected[c("total", "sub")])
})

# --- Response range for reversed items ---

test_that("reversed items without min and max give one warning naming the range used", {
  d <- data.frame(r_1 = c(2, 3, 4), r_2 = c(4, 3, 2), s_1 = c(1, 2, 3), s_2 = c(3, 3, 1),
                  p_1 = c(1, 2, 3), p_2 = c(1, 2, 3))
  keys <- list(r = c("r_1", "-r_2"), s = c("s_1", "-s_2"), p = c("p_1", "p_2"))
  score <- function(scales = names(keys), ...) {
    scoreItemsMultiFast(scales, d, manual_keys = keys[scales], ...)$scores
  }

  w <- testthat::capture_warnings(scores <- score())
  expect_length(w, 1)
  expect_match(w, "r (2 to 4), s (1 to 3).", fixed = TRUE)
  expect_equal(scores$r, c(2, 3, 4))

  expect_warning(scores <- score("r", min = 1), "r (1 to 4)", fixed = TRUE)
  expect_equal(scores$r, c(1.5, 2.5, 3.5))

  expect_no_warning(scores <- score(min = 1, max = 7))
  expect_equal(scores$r, c(3, 4, 5))
  expect_no_warning(score("p"))
})
