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

## Column 25 contains the literal code 00000 on these rows and no "?".
zero_rows <- c(
  3, 6, 10, 14, 18, 20, 22, 26, 30, 39, 48, 62, 72, 78, 90, 93, 95, 99,
  101, 103, 108, 116, 120, 123, 139, 140, 144, 146, 150, 151, 157, 160, 163,
  167, 171, 184, 185, 195, 196, 199, 200, 210, 215, 217, 238, 242, 259, 261,
  263, 269, 279, 281, 285, 288, 291, 295
)
expect_true(is.factor(colic$lesion_type1))
expect_identical(colic$lesion_type1 == "00000", seq_len(300) %in% zero_rows)

## Column 10 includes two occurrences of the undocumented refill code 3.
expect_identical(which(colic$capillayr_refill_time == "3"), c(79L, 86L))

## Both cyanotic colours belong to the same group.
group_by_colour <- c(
  normal_pink = "normal", bright_pink = "normal", pale_pink = "shock",
  pale_cyanotic = "serious", bright_red = "septic", dark_cyanotic = "serious"
)
expected_group <- unname(group_by_colour[as.character(colic$mucous_membranes_col)])
expect_identical(
  colic$mucous_membranes_group,
  factor(expected_group, levels = c("normal", "septic", "serious", "shock"))
)

## The derived temperature scores reverse the order of the UCI codes.
scores <- match(colic$temp_extreme, c("cold", "cool", "warm", "normal"))
expect_equal(colic$temp_extreme_num, scores)
expect_identical(colic$temp_extreme_ordered, ordered(scores, levels = 1:4))
