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
