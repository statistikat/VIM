utils::data("colic", package = "VIM")

## Column 2 of UCI's horse-colic.data has code 9 on these rows and 1
## everywhere else. The codebook does not define 9 (#119).
code_9_rows <- c(
  4, 10, 14, 17, 24, 40, 42, 56, 75, 76, 83, 104,
  110, 136, 192, 213, 228, 230, 245, 253, 256, 263, 276, 288
)
expected_age <- rep("adult", 300)
expected_age[code_9_rows] <- "unresolved_9"
expect_identical(colic$age, factor(expected_age, levels = c("adult", "unresolved_9")))
