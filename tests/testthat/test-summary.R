context("Testing summary outputs")

test_that("Summaries are produced", {
  result <- evaluate_promise(summary(Easplist), print = TRUE)
  expect_true(grepl("object", result$output))
  result <- evaluate_promise(summary(Easplist, "Cyperus pap"),
    print = TRUE
  )
  expect_true(grepl("Cyperus", result$output))
  expect_error(summary(Easplist, 1000000000))
  expect_error(summary(Easplist, 1, display = "artist"))
})

test_that("Summaries and prints handle basionyms", {
  tmp <- Easplist
  basionym(tmp, 50074) <- 53097
  expect_true(validObject(tmp))
  result <- evaluate_promise(summary(tmp), print = TRUE)
  expect_true(grepl("validation of 'taxlist' object: TRUE", result$output))
  result_print <- evaluate_promise(print(tmp), print = TRUE)
  expect_true(grepl("validation of 'taxlist' object: TRUE", result_print$output))
  for (res in list(
    evaluate_promise(summary(tmp, 50074), print = TRUE),
    evaluate_promise(print(tmp, 50074), print = TRUE)
  )) {
    lines <- trimws(strsplit(res$output, "\r?\n")[[1]])
    idx <- match("# basionym:", lines)
    expect_false(is.na(idx))
    expect_equal(lines[idx + 1], "53097 Pteris interrupta Willd.")
  }
  tmp_bad <- tmp
  tmp_bad@taxonRelations$Basionym[1] <- -999999L
  expect_error(validObject(tmp_bad))
  tmp_bad@taxonRelations$Basionym[1] <- 53097L
  expect_error(validObject(tmp_bad))
})
