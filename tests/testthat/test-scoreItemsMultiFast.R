
# --- Example Usage from Docstring ---
# Create some dummy data
set.seed(123)
mc_items_fast <- data.frame(
  firstscale.1 = sample(1:5, 20, replace = TRUE),
  firstscale.2 = sample(1:5, 20, replace = TRUE),
  firstscale_3r = sample(1:5, 20, replace = TRUE), # conceptually reversed
  secondscale_1 = sample(1:7, 20, replace = TRUE),
  secondscale_2r = sample(1:7, 20, replace = TRUE), # conceptually reversed
  secondscale_3 = sample(1:7, 20, replace = TRUE),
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
  exclude = TRUE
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
