## ----setup, include = FALSE---------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>")
run <- requireNamespace("mclust", quietly = TRUE)
knitr::opts_chunk$set(eval = run)

## -----------------------------------------------------------------------------
library(lpaport)
dim(inquiry_sim)
recipe <- lpa_example_recipe()
recipe

## -----------------------------------------------------------------------------
small <- lpa_recipe(
  inputs = lpa_input(c("q1_answer", "q1_reason", "q2"), values = c(0, 1), missing = 0),
  lpa_combine("q1", c("q1_answer", "q1_reason"),
              rbind(c(0, 0, 1), c(0, 1, 2), c(1, 0, 3), c(1, 1, 4))),
  lpa_weighted_mean("score", c("q1", "q2"), c(1.5, 0.5))
)

## -----------------------------------------------------------------------------
library(mclust)
dims <- c("PROBLEM", "QUESTION", "HYPOTHESIS", "DESIGN", "ANALYSIS", "CONCLUSION")
scores <- local({
  items <- paste0("I", 1:18)
  cat4 <- sapply(items, function(i) {
    a <- inquiry_sim[[paste0(i, "_answer")]]
    r <- inquiry_sim[[paste0(i, "_reason")]]
    1 + r + 2 * a
  })
  sapply(seq_along(dims), function(k) cat4[, (k - 1) * 3 + 1:3] %*% c(1.2, 0.8, 1.0) / 3)
})
colnames(scores) <- dims
fit <- Mclust(scores, G = 4, modelNames = "EEI", verbose = FALSE)

## -----------------------------------------------------------------------------
path <- tempfile(fileext = ".json")
model <- lpa_export(
  fit, path, order = "mean",
  labels = c("Developing", "Design-leaning", "Question-leaning", "Proficient"),
  borderline = 0.70, preprocess = recipe, raw_data = inquiry_sim
)
model
model$meta$recipe_check

## -----------------------------------------------------------------------------
lpa_check(fit, path)
cases <- lpa_test_cases(fit, model, raw_data = inquiry_sim)
lpa_conform(model, cases)

## ----eval = FALSE-------------------------------------------------------------
# lpa_test_cases(fit, model, raw_data = inquiry_sim, file = "test_cases.json")

## -----------------------------------------------------------------------------
new <- inquiry_sim[1:4, ]
new$I1_answer[2] <- NA     # unanswered tier: counted as wrong by this recipe
new$I1_answer[3] <- 5      # impossible value: refused, not classified
out <- lpa_score(model, new)
out[, c("status", "profile", "label", "confidence", "borderline", "second_profile", "note")]

## ----eval = FALSE-------------------------------------------------------------
# # JavaScript
# #   const model = LpaPort.load(json);
# #   model.score({I1_answer: 1, I1_reason: 0, ...});
# #
# # Python
# #   model = lpaport.load("model.json")
# #   model.score({"I1_answer": 1, "I1_reason": 0, ...})

