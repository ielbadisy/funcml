library(funcml)

# Data with factor levels whose dummy-column names are not syntactic, in the style of
# age bands (`grp35-44`, `grp75+`), a binary outcome, and a noisy numeric signal.
make_special_names <- function(n = 240, seed = 7) {
  set.seed(seed)
  grp <- factor(sample(c("35-44", "45-54", "75+", "e f"), n, replace = TRUE))
  x1 <- stats::rnorm(n)
  x2 <- stats::runif(n)
  eta <- 1.2 * x1 + ifelse(grp == "75+", 1, -0.3)
  y <- factor(ifelse(stats::runif(n) < stats::plogis(eta), "yes", "no"), levels = c("no", "yes"))
  data.frame(y = y, grp = grp, x1 = x1, x2 = x2)
}

auc_of <- function(prob, y, positive) {
  r <- rank(prob)
  pos <- y == positive
  (sum(r[pos]) - sum(pos) * (sum(pos) + 1) / 2) / (sum(pos) * sum(!pos))
}

test_that("compare() keeps per-fold details when run on several cores", {
  skip_on_os("windows")
  cmp <- compare(
    data = mtcars, formula = mpg ~ wt + hp, models = c("glm", "rpart"),
    resampling = cv(3, seed = 1), metrics = c("rmse", "mae"), ncores = 2, seed = 1
  )
  expect_true(all(vapply(cmp$details, function(x) is.data.frame(x$folds) && nrow(x$folds) > 0L, logical(1))))
  seq_cmp <- compare(
    data = mtcars, formula = mpg ~ wt + hp, models = c("glm", "rpart"),
    resampling = cv(3, seed = 1), metrics = c("rmse", "mae"), ncores = 1, seed = 1
  )
  expect_equal(cmp$results, seq_cmp$results)
})

test_that("default glmnet is not an intercept-only model", {
  skip_if_not_installed("glmnet")
  d <- transform(mtcars, am = factor(am))
  fit_g <- fit(am ~ wt + hp + mpg, d, "glmnet")
  prob <- predict(fit_g, d, type = "prob")
  expect_gt(stats::sd(prob[, 2]), 0.05)
  expect_gt(auc_of(prob[, 2], d$am, "1"), 0.8)
})

test_that("glmnet with a given lambda fits along a path and does not return an empty model", {
  skip_if_not_installed("glmnet")
  set.seed(3)
  n <- 3000
  d <- data.frame(matrix(stats::rnorm(n * 40), n, 40))
  d$y <- factor(ifelse(stats::runif(n) < stats::plogis(d$X1 - d$X2 + 0.5 * d$X3), "yes", "no"), levels = c("no", "yes"))
  fit_g <- fit(y ~ ., d, "glmnet", spec = list(alpha = 0, lambda = 1e-4))
  path <- fit_g$state$state$lambda
  expect_gt(length(path), 1L)
  expect_true(any(abs(path - 1e-4) < 1e-12))
  prob <- predict(fit_g, d, type = "prob")
  expect_gt(stats::sd(prob[, 2]), 0.05)
})

test_that("glmnet accepts a single predictor", {
  skip_if_not_installed("glmnet")
  fit_g <- fit(mpg ~ wt, mtcars, "glmnet")
  pred <- predict(fit_g, mtcars)
  expect_length(pred, nrow(mtcars))
  expect_gt(stats::cor(pred, mtcars$mpg), 0.7)
})

test_that("gam handles non-syntactic dummy names and low-cardinality predictors", {
  skip_if_not_installed("mgcv")
  d <- make_special_names()
  fit_g <- fit(y ~ ., d, "gam")
  prob <- predict(fit_g, d[1:30, ], type = "prob")
  expect_equal(dim(prob), c(30L, 2L))
  expect_false(anyNA(prob))
  # binary and few-valued numeric predictors enter linearly instead of failing
  fit_c <- fit(mpg ~ cyl + gear + am + wt, mtcars, "gam")
  expect_length(predict(fit_c, mtcars), nrow(mtcars))
})

test_that("randomForest predicts with non-syntactic dummy names", {
  skip_if_not_installed("randomForest")
  d <- make_special_names()
  fit_r <- fit(y ~ ., d[1:180, ], "randomForest")
  prob <- predict(fit_r, d[181:240, ], type = "prob")
  expect_equal(dim(prob), c(60L, 2L))
  expect_false(anyNA(prob))
})

test_that("adaboost handles non-syntactic names and keeps the class order", {
  skip_if_not_installed("ada")
  d <- make_special_names()
  fit_a <- fit(y ~ ., d, "adaboost")
  prob <- predict(fit_a, d, type = "prob")
  expect_equal(colnames(prob), levels(d$y))
  expect_gt(auc_of(prob[, "yes"], d$y, "yes"), 0.7)
  # levels whose sorted order differs from the factor order must not swap the columns
  d2 <- d
  d2$y <- factor(ifelse(d$y == "yes", "b_case", "a_control"), levels = c("b_case", "a_control"))
  fit_b <- fit(y ~ ., d2, "adaboost")
  prob_b <- predict(fit_b, d2, type = "prob")
  expect_equal(colnames(prob_b), levels(d2$y))
  expect_gt(auc_of(prob_b[, "b_case"], d2$y, "b_case"), 0.7)
})

test_that("ensemble default base learners exclude glm for a multiclass outcome", {
  multi <- funcml:::.ensemble_default_learners("classification", levels = c("a", "b", "c"))
  binary <- funcml:::.ensemble_default_learners("classification", levels = c("a", "b"))
  expect_false("glm" %in% multi)
  expect_true("glm" %in% binary)
  expect_true(length(multi) >= 2L)
})

test_that("stacking and superlearner run on a multiclass outcome", {
  d <- iris
  names(d)[5] <- "y"
  # explicit fast base learners keep this test quick
  for (id in c("stacking", "superlearner")) {
    fit_e <- fit(y ~ ., d, id, spec = list(learners = c("rpart", "kknn")))
    prob <- predict(fit_e, d[c(1, 51, 101), ], type = "prob")
    expect_equal(dim(prob), c(3L, 3L))
    expect_equal(unname(rowSums(prob)), rep(1, 3), tolerance = 1e-6)
  }
})

test_that("defaulttunegrid() returns grids, and NULL for learners without hyperparameters", {
  g <- defaulttunegrid("rpart")
  expect_s3_class(g, "data.frame")
  expect_gt(nrow(g), 1L)
  expect_true(all(c("cp", "minsplit") %in% names(g)))
  g_rf <- defaulttunegrid("ranger", data = mtcars, formula = mpg ~ .)
  expect_true(all(g_rf$mtry >= 1L & g_rf$mtry <= 10L))
  for (id in c("glm", "lda", "qda", "fda", "stacking", "superlearner")) {
    expect_null(defaulttunegrid(id))
  }
  expect_error(defaulttunegrid("not_a_learner"), "Unknown learner")
})

test_that("tune() and compare(tune = TRUE) work without a grid", {
  tn <- tune(mtcars, mpg ~ wt + hp, "rpart", resampling = cv(3, seed = 1), metric = "rmse")
  expect_s3_class(tn, "funcml_tune")
  expect_error(
    tune(mtcars, mpg ~ wt + hp, "glm", resampling = cv(3, seed = 1), metric = "rmse"),
    "no tunable hyperparameters"
  )
  cmp <- compare(
    data = mtcars, formula = mpg ~ wt + hp, models = c("rpart", "glm"),
    resampling = cv(3, seed = 1), metrics = "rmse", tune = TRUE, metric = "rmse", seed = 1
  )
  expect_setequal(cmp$results$model, c("rpart", "glm"))
  expect_true(cmp$results$tuned[cmp$results$model == "rpart"])
  expect_false(cmp$results$tuned[cmp$results$model == "glm"])
  # a grid supplied for one learner is used, the other falls back to its default grid
  cmp2 <- compare(
    data = mtcars, formula = mpg ~ wt + hp, models = c("rpart", "kknn"),
    resampling = cv(3, seed = 1), metrics = "rmse", tune = TRUE, metric = "rmse",
    grids = list(rpart = data.frame(cp = c(0.01, 0.05))), seed = 1
  )
  expect_setequal(cmp2$results$model, c("rpart", "kknn"))
})

test_that("bart fits give the same predictions after saveRDS()/readRDS()", {
  skip_if_not_installed("dbarts")
  set.seed(1)
  d <- data.frame(x1 = stats::rnorm(150), x2 = stats::rnorm(150))
  d$y <- factor(ifelse(d$x1 + stats::rnorm(150) > 0, "yes", "no"))
  m <- fit(y ~ ., data = d, model = "bart", spec = list(ndpost = 100, nskip = 20))
  p1 <- predict(m, d[1:10, ], type = "prob")
  f <- tempfile(fileext = ".rds")
  saveRDS(m, f)
  p2 <- predict(readRDS(f), d[1:10, ], type = "prob")
  expect_equal(p2, p1)
})

test_that("mlp runs on the densemlp engine for regression, binary and multiclass", {
  spec <- list(hidden_units = 8L, epochs = 10L, batch_size = 16L, patience = 3L, lr = 0.01)

  fit_r <- fit(mpg ~ wt + hp + disp, mtcars, "mlp", spec = spec)
  pred_r <- predict(fit_r, mtcars[1:5, ])
  expect_type(pred_r, "double")
  expect_length(pred_r, 5L)
  expect_true(all(is.finite(pred_r)))

  d_bin <- mtcars
  d_bin$am <- factor(d_bin$am, labels = c("auto", "manual"))
  fit_b <- fit(am ~ wt + hp + qsec, d_bin, "mlp", spec = spec)
  prob_b <- predict(fit_b, d_bin[1:4, ], type = "prob")
  expect_equal(colnames(prob_b), c("auto", "manual"))
  expect_equal(unname(rowSums(prob_b)), rep(1, 4), tolerance = 1e-6)
  expect_s3_class(predict(fit_b, d_bin[1:4, ], type = "class"), "factor")

  d_multi <- iris
  names(d_multi)[5] <- "y"
  fit_m <- fit(y ~ ., d_multi, "mlp", spec = spec)
  prob_m <- predict(fit_m, d_multi[c(1, 51, 101), ], type = "prob")
  expect_equal(dim(prob_m), c(3L, 3L))
  expect_equal(colnames(prob_m), levels(d_multi$y))

  expect_true("mlp" %in% learners())
})

test_that("mlp warns on arguments the densemlp engine does not support", {
  spec <- list(hidden_units = 4L, epochs = 5L, patience = 2L)
  # weight_decay only exists from densemlp 0.9.3.
  wd <- if (utils::packageVersion("densemlp") >= "0.9.3") list(weight_decay = 1e-3)
  expect_warning(
    fit(mpg ~ wt + hp, mtcars, "mlp", spec = c(spec, list(activation = "tanh"), wd)),
    "ignores: activation = tanh\\.$"
  )
  expect_no_warning(
    fit(mpg ~ wt + hp, mtcars, "mlp", spec = c(spec, list(activation = "relu", optimizer = "adam", device = "cpu")))
  )
  g <- defaulttunegrid("mlp")
  expect_false("weight_decay" %in% names(g))
})

test_that("stacking fits its meta-learner on out-of-fold base predictions", {
  skip_if_not_installed("rpart")
  set.seed(40)
  dat <- data.frame(x1 = rnorm(150), x2 = rnorm(150))
  dat$y <- dat$x1 + rnorm(150)
  spec <- list(
    learners = c("glm", "rpart"),
    learner_specs = list(rpart = list(cp = 0, minsplit = 2, minbucket = 1))
  )
  f1 <- fit(y ~ x1 + x2, data = dat, model = "stacking", spec = spec, seed = 1)
  meta_x <- f1$state$meta_x
  expect_false(is.null(meta_x))
  expect_equal(dim(meta_x), c(150L, 2L))
  # a fully grown tree reproduces y in sample; its out-of-fold predictions do not
  X <- funcml:::.encode_new(f1, dat, na_action = stats::na.fail)
  in_sample <- funcml:::.ensemble_predict_base_models(
    f1$state$base_models, X, "regression", NULL
  )$rpart
  expect_gt(cor(in_sample, dat$y), 0.99)
  expect_lt(cor(meta_x[, "rpart"], dat$y), 0.9)
  expect_equal(f1$state$folds, 5L)

  f2 <- fit(y ~ x1 + x2, data = dat, model = "stacking", spec = spec, seed = 1)
  f3 <- fit(y ~ x1 + x2, data = dat, model = "stacking", spec = spec, seed = 2)
  expect_equal(f1$state$meta_x, f2$state$meta_x)
  expect_equal(predict(f1, dat[1:5, ]), predict(f2, dat[1:5, ]))
  expect_false(isTRUE(all.equal(f1$state$meta_x, f3$state$meta_x)))
  f4 <- fit(y ~ x1 + x2, data = dat, model = "stacking",
            spec = c(spec, list(folds = 3L)), seed = 1)
  expect_equal(f4$state$folds, 3L)
})

test_that("bart forwards the k, power and base priors", {
  skip_if_not_installed("dbarts")
  set.seed(41)
  dat <- data.frame(x1 = rnorm(120), x2 = rnorm(120))
  dat$y <- factor(ifelse(dat$x1 + rnorm(120, sd = 0.5) > 0, "b", "a"))
  spec <- list(ndpost = 50, nskip = 20)
  p <- function(extra) {
    f <- fit(y ~ x1 + x2, dat, "bart", spec = c(spec, extra), seed = 1)
    predict(f, dat, type = "prob")[, "b"]
  }
  expect_gt(mean(abs(p(list(k = 0.5)) - p(list(k = 5)))), 1e-3)     # k was unreachable before
  expect_gt(mean(abs(p(list(power = 1)) - p(list(power = 4)))), 1e-3)
  g <- defaulttunegrid("bart")
  expect_true(all(c("ntree", "k", "power") %in% names(g)))
})
