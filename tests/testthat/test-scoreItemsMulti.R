test_that("scale scoring gives correct alphas", {
  load("df_example.RData")
  temp_normal <- scoreItemsMulti(scalenames = c("over_h", "ji_quant"), dataframe = df_example, exclude = TRUE,
                                 min = 1, max = 5)
  temp_manual <- scoreItemsMulti(scalenames = c("over_h", "ji_quant"), dataframe = df_example, exclude = TRUE,
                                 manual_keys = list(ji_quant = c("ji_quant_1_t1", "-ji_quant_2_t1", "ji_quant_3_t1", "ji_quant_4_t1")),
                                 min = 1, max = 5)
  expect_equal(temp_normal$alpha$ji_quant, 0.8822782)
  expect_equal(temp_manual$alpha$ji_quant, 0.8822782)
  })

# temp_manual2 <- scoreItemsMulti(scalenames = c("over_h", "ceng", "hapa", "sup_su", "sup_fam"), dataframe = df_example, exclude = TRUE,
#                                 manual_keys = list(over_h = c("over_h_1_t1", "over_h_2_t1", "-over_h_3_t1"),
#                                                    hapa = c("hapa_1_t1", "-hapa_2_t1", "hapa_3_t1", "hapa_4_t1")))

# --- Response range for reversed items ---

# 1-7 response scale on which nobody chose 1 or 7; r_3 is reverse-worded
range_items <- data.frame(
  r_1 = c(2, 3, 4, 5, 6, 3, 5, 2), r_2 = c(2, 4, 4, 5, 6, 3, 4, 3), r_3 = c(5, 5, 4, 3, 2, 5, 3, 5),
  p_1 = c(1, 2, 3, 4, 5, 2, 4, 1), p_2 = c(1, 3, 3, 4, 5, 2, 3, 2), p_3 = c(2, 2, 3, 4, 5, 2, 4, 1)
)
range_keys <- list(r = c("r_1", "r_2", "-r_3"))
true_r <- rowMeans(cbind(range_items$r_1, range_items$r_2, 8 - range_items$r_3))

test_that("automatically reversed items without min and max give one warning", {
  w <- capture_warnings(
    scores <- suppressMessages(scoreItemsMulti(c("r", "p"), range_items))$scores
  )
  w <- grep("min", w, value = TRUE, fixed = TRUE)
  expect_length(w, 1)
  expect_match(w, "observed in the data: r (2 to 6).", fixed = TRUE)
  expect_equal(scores$p, rowMeans(range_items[4:6]), ignore_attr = TRUE)
})

test_that("manually reversed items without min or max give a warning", {
  expect_warning(scoreItemsMulti("r", range_items, manual_keys = range_keys),
                 "r (2 to 6)", fixed = TRUE)
  expect_warning(scoreItemsMulti("r", range_items, manual_keys = range_keys, min = 1),
                 "r (1 to 6)", fixed = TRUE)
})

test_that("supplied min and max are used without a warning", {
  expect_no_warning(manual <- scoreItemsMulti("r", range_items, manual_keys = range_keys, min = 1, max = 7))
  expect_equal(manual$scores$r, true_r)
  expect_no_warning(auto <- suppressMessages(scoreItemsMulti("r", range_items, min = 1, max = 7)))
  expect_equal(auto$scores$r, true_r)
})

test_that("scales without reversed items do not warn about the range", {
  expect_no_warning(scoreItemsMulti("p", range_items))
})

test_that("labelled SPSS items can be reversed", {
  labelled <- range_items
  labelled[] <- lapply(labelled, function(x) {
    structure(x, labels = c(low = 1, high = 7), class = c("haven_labelled", "vctrs_vctr", "double"))
  })
  expect_warning(scores <- scoreItemsMulti("r", labelled, manual_keys = range_keys)$scores,
                 "r (2 to 6)", fixed = TRUE)
  expect_equal(scores$r, true_r) # 2 + 6 equals 1 + 7
  expect_warning(scores <- scoreItemsMultiFast("r", labelled, manual_keys = range_keys)$scores,
                 "r (2 to 6)", fixed = TRUE)
  expect_equal(scores$r, true_r)
})

# --- Row alignment ---

na_items <- range_items
na_items[2, c("r_1", "r_2")] <- NA # excluded: 2 of 3 items missing
na_items[7, "r_2"] <- NA
na_items[3, "p_1"] <- NA
na_items[5, c("p_1", "p_2", "p_3")] <- NA
na_keys <- list(r = c("r_1", "r_2", "-r_3"), p = c("p_1", "p_2", "p_3"))
score_na <- function(...) {
  scoreItemsMulti(c("r", "p"), na_items, manual_keys = na_keys, min = 1, max = 7, ...)$scores
}
na_r <- cbind(na_items$r_1, na_items$r_2, 8 - na_items$r_3)
na_p <- unname(as.matrix(na_items[c("p_1", "p_2", "p_3")]))

test_that("scores are aligned and NA in place by default", {
  scores <- score_na()
  expect_equal(scores$r, replace(rowMeans(na_r, na.rm = TRUE), 2, NA))
  expect_equal(scores$p, replace(rowMeans(na_p, na.rm = TRUE), 5, NA))
})

test_that("missing = FALSE gives NA for incomplete rows instead of dropping them", {
  # r and p each have two incomplete rows, so this used to misalign silently
  scores <- score_na(missing = FALSE)
  expect_equal(scores$r, rowMeans(na_r))
  expect_equal(scores$p, rowMeans(na_p))
  expect_equal(which(is.na(scores$r)), c(2, 7))
  expect_equal(which(is.na(scores$p)), c(3, 5))

  none_complete <- na_items
  none_complete$p_1 <- c(NA, 1, NA, 2, NA, 3, NA, 4)
  none_complete$p_2 <- c(1, NA, 2, NA, 3, NA, 4, NA)
  expect_error(
    scoreItemsMulti("p", none_complete, manual_keys = na_keys["p"], missing = FALSE),
    "No complete rows for scale 'p'"
  )
})

test_that("totals = TRUE does not turn unanswered or excluded rows into 0", {
  scores <- suppressWarnings(score_na(totals = TRUE)) # psych warns about totals
  expect_equal(scores$r, replace(rowSums(na_r, na.rm = TRUE), 2, NA))
  expect_equal(scores$p, replace(rowSums(na_p, na.rm = TRUE), 5, NA))

  scores <- suppressWarnings(score_na(totals = TRUE, missing = FALSE))
  expect_equal(scores$r, rowSums(na_r))
})
