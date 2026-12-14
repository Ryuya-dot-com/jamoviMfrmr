library(jamoviMfrmr)
exampleData <- function(name) {
  read.csv(system.file("examples", paste0("rubric-", name, ".csv"),
                        package = "jamoviMfrmr", mustWork = TRUE))
}
wide <- exampleData("wide")
long <- exampleData("long")
plan <- exampleData("planning")

checkValues <- function(x, expected) {
  stopifnot(length(x) == length(expected), all(is.finite(x)), all(abs(x - expected) < 1e-7))
}
invalid <- function(expr, text) {
  error <- tryCatch({force(expr); NULL}, error = identity)
  stopifnot(inherits(error, "error"), grepl(text, conditionMessage(error), fixed = TRUE))
}
ratings <- function(x = wide, ...) {
  ratingScale(x, layout = "wide", person = Person, rater = Rater, responseId = EssayID,
              facets = Task, criteria = c(Content, Organization, Language), ...)$report
}
measures <- function(report) report$get("personDetails")$get("personMeasures")$asDF
stopifnot(!is.null(ratingScale(wide)$report$get("instructions")),
          !is.null(generalizability(plan)$report$get("instructions")))
audit <- ratings(inspectOnly = TRUE)
counts <- audit$get("scoringSheet")$asDF
stopifnot(counts$inputRows == 15, counts$cells == 45, counts$used == 44,
          counts$omitted == 1, counts$persons == 6, counts$performances == 12,
          counts$raters == 3, is.null(audit$get("personDetails")))

# Reference values come from the saved jaspMfrmr 0.2.0 examples.
a <- ratings(compareRaters = TRUE, panelA = "R01", panelB = "R02, R03", showPanelLinks = TRUE,
             showRScript = TRUE)
b <- ratingScale(long, person = Person, rater = Rater, responseId = EssayID,
                 facets = Task, criterion = Criterion, score = Score)$report
stopifnot(b$get("scoringSheet")$asDF$inputRows == 45, identical(measures(a)$Person, measures(b)$Person))
for (key in c("EAP", "PosteriorSD", "FairM")) checkValues(measures(a)[[key]], measures(b)[[key]])
checkValues(measures(a)$EAP[1], -1.37583811689542)
contrast <- a$get("panelContrast")$asDF
checkValues(c(contrast$Estimate, contrast$SE, contrast$Lower, contrast$Upper),
            c(1.24783615794736, 0.713094108061569, -0.149802611441027, 2.64547492733575))
stopifnot(contrast$SharedPersons == 5, contrast$SharedResponses == 2, nrow(a$get("panelLinks")$asDF) == 2)

anchors <- "Facet,Level,Anchor;Person,P02,-0.5;Person,P04,1"
fixed <- measures(ratings(estimationMethod = "JML", useAnchors = TRUE, anchorCells = anchors))
idx <- match(c("P02", "P04"), fixed$Person)
checkValues(fixed$Estimate[idx], c(-0.5, 1))
stopifnot(all(is.na(fixed$ModelSE[idx])))
bad <- wide
bad$Content[2] <- 1.5
invalid(ratings(bad), "integer")
invalid(ratings(useAnchors = TRUE, anchorCells = anchors), "JML")
invalid(ratings(measurementModel = "GMFRM", estimationMethod = "JML"), "MML")

planning <- function(...) {
  generalizability(plan, person = Person, rater = Rater, task = Task,
                   criteria = c(Content, Organization, Language), ...)$report
}
weights <- "Criterion,Weight;Content,0.5;Organization,0.3;Language,0.2"
weighted <- planning(customWeights = TRUE, weightCells = weights, showRScript = TRUE)
crossed <- weighted$get("plans")$asDF
checkValues(crossed$G, rep(0.787648042787756, 2))
checkValues(crossed$Phi, c(0.597339447486362, 0.552064827918461))
stopifnot(all(crossed$TotalRatingsPerPerson == 2), all(crossed$Ratings == 6))
nested <- planning(design = "nested")$get("plans")$asDF
stopifnot(nrow(nested) == 2, all(is.finite(nested$G)), all(is.finite(nested$Phi)))
invalid(planning(customWeights = TRUE, weightCells = "Criterion,Weight;Content,1"), "criterion")

# Replay the generated R commands with the same CSV, without a file dialog.
replay <- function(report, name) {
  env <- new.env()
  path <- system.file("examples", paste0("rubric-", name, ".csv"),
                      package = "jamoviMfrmr", mustWork = TRUE)
  env$file.choose <- function() path
  code <- parse(text = report$get("modelScript")$content)
  invisible(capture.output(eval(code, env)))
  env
}
fit <- replay(a, "wide")$fit
checkValues(as.data.frame(fit, component = "person")$EAP, measures(a)$EAP)
d <- replay(weighted, "planning")$d
checkValues(d$G, crossed$G)
checkValues(d$Phi, crossed$Phi)
cat("Scoring sheets, scores, contrasts, anchors, scoring plans and exported R code passed.\n")
