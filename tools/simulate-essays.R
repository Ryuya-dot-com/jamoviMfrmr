# Run from the repository root with Rscript --vanilla tools/simulate-essays.R
set.seed(20261214, kind = "Mersenne-Twister", normal.kind = "Inversion")
ability <- rnorm(30, sd = 1.2)
severity <- c(R01 = 0.8, R02 = -0.8, R03 = 0)
task <- c("Essay A" = -0.5, "Essay B" = 0.5)
criterion <- c(Content = -0.5, Organization = 0, Language = 0.5)
steps <- c(-1.6, 0, 1.6)

# All three raters score the same two essays from each writer.
design <- expand.grid(rater = names(severity), task = names(task),
                      writer = seq_along(ability), stringsAsFactors = FALSE)
sheet <- data.frame(
  Person = sprintf("P%02d", design$writer),
  EssayID = sprintf("E%02d", ceiling(seq_len(nrow(design)) / length(severity))),
  Rater = design$rater,
  Task = design$task
)
location <- ability[design$writer] - severity[sheet$Rater] - task[sheet$Task]
for (name in names(criterion)) {
  # Rating scale model with log(P(k) / P(k - 1)) = x - steps[k].
  sheet[[name]] <- vapply(location - criterion[[name]], function(x) {
    weights <- exp(c(0, cumsum(x - steps)))
    sum(runif(1) > cumsum(weights / sum(weights))[seq_along(steps)])
  }, integer(1))
}
scores <- as.matrix(sheet[names(criterion)])
stopifnot(all(table(sheet$EssayID, sheet$Rater) == 1L), length(scores) == 540L,
          all(0:3 %in% scores), all(scores %in% 0:3))
write.csv(sheet, "docs/examples/essay-ratings.csv", quote = FALSE, row.names = FALSE)
