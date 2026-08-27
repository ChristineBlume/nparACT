library(nparACT)

minutes <- seq.POSIXt(
  as.POSIXct("2026-01-01 00:00:00", tz = "UTC"),
  by = "min",
  length.out = 2 * 24 * 60
)
daily_activity <- c(rep(0.5, 5 * 60), rep(2, 10 * 60), rep(1, 9 * 60))
cutoff_signal <- data.frame(
  date = format(minutes, "%Y-%m-%d", tz = "UTC"),
  time = format(minutes, "%H:%M:%S", tz = "UTC"),
  activity = rep(daily_activity, 2)
)

assert_cutoff_results <- function(without_cutoff, with_cutoff, columns,
                                  flexible = FALSE) {
  stopifnot(
    identical(names(without_cutoff), columns),
    identical(names(with_cutoff), columns),
    identical(unname(without_cutoff$L5), 0.5),
    identical(unname(with_cutoff$L5), 0),
    identical(unname(without_cutoff$M10), 2),
    identical(unname(with_cutoff$M10), 2),
    identical(unname(without_cutoff$RA), 0.6),
    identical(unname(with_cutoff$RA), 1)
  )
  if (flexible) {
    stopifnot(
      identical(unname(without_cutoff$Lflex), 0.5),
      identical(unname(with_cutoff$Lflex), 0)
    )
  }
}

base_columns <- c(
  "IS", "IV", "RA", "L5", "L5_starttime", "M10", "M10_starttime"
)
flex_columns <- c(base_columns, "Lflex", "Lflex_starttime")

base_without_cutoff <- nparACT_base(
  "cutoff_signal", SR = 1 / 60, cutoff = 0, plot = FALSE
)
base_with_cutoff <- nparACT_base(
  "cutoff_signal", SR = 1 / 60, cutoff = 1, plot = FALSE
)
assert_cutoff_results(base_without_cutoff, base_with_cutoff, base_columns)

flex_without_cutoff <- nparACT_flex(
  "cutoff_signal", SR = 1 / 60, cutoff = 0, minutes = 300, plot = FALSE
)
flex_with_cutoff <- nparACT_flex(
  "cutoff_signal", SR = 1 / 60, cutoff = 1, minutes = 300, plot = FALSE
)
assert_cutoff_results(
  flex_without_cutoff, flex_with_cutoff, flex_columns, flexible = TRUE
)

test_directory <- tempfile("nparACT-cutoff-")
dir.create(test_directory)
on.exit(unlink(test_directory, recursive = TRUE), add = TRUE)
utils::write.table(
  cutoff_signal,
  file.path(test_directory, "signal.txt"),
  row.names = FALSE,
  col.names = FALSE,
  quote = FALSE
)

base_loop_without_cutoff <- nparACT_base_loop(
  test_directory, SR = 1 / 60, cutoff = 0, plot = FALSE
)
base_loop_with_cutoff <- nparACT_base_loop(
  test_directory, SR = 1 / 60, cutoff = 1, plot = FALSE
)
assert_cutoff_results(
  base_loop_without_cutoff, base_loop_with_cutoff, base_columns
)

flex_loop_without_cutoff <- nparACT_flex_loop(
  test_directory, SR = 1 / 60, cutoff = 0, minutes = 300, plot = FALSE
)
flex_loop_with_cutoff <- nparACT_flex_loop(
  test_directory, SR = 1 / 60, cutoff = 1, minutes = 300, plot = FALSE
)
assert_cutoff_results(
  flex_loop_without_cutoff,
  flex_loop_with_cutoff,
  flex_columns,
  flexible = TRUE
)

strict_cutoff <- nparACT:::nparACT_auxfunctions1$nparACT_filt(
  data.frame(activity = c(0.5, 1)), 2, cutoff = 1
)
stopifnot(identical(strict_cutoff$activity, c(0, 1)))
