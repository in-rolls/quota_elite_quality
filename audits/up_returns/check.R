root <- "audits/up_returns"
expected <- read.csv(file.path(root, "comparison.csv"))
columns <- c("base", "five", "all")
values <- lapply(columns, function(scenario) {
  load_table <- function(name) {
    read.csv(file.path(root, "results", scenario, paste0(name, ".csv")))
  }
  x <- subset(load_table("elite"), year == 2010 & outcome == "graduate_plus")
  stopifnot(nrow(x) == 1, x$n %in% c(51566, 51569))
  c(100 * x$estimate, load_table("meta")$pooled[1])
})
actual <- do.call(cbind, values)
stopifnot(identical(dim(actual), c(nrow(expected), 3L)),
          all(is.finite(actual)), max(abs(actual - as.matrix(expected[columns]))) < 1e-7)
print(expected, row.names = FALSE)
