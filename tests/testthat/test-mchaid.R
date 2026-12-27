test_that("the tree of the Titanic table is the one given by Stata", {
  expect_equal(fit$N_clusters, 7L)
  expect_equal(unname(fit$sizes), c(180, 59, 630, 862, 145, 129, 196))
  expect_equal(mchaid_node_labels(fit, FALSE)[6], "Sex = Female & Class in {2nd, Crew}")
  expect_equal(round(summary(fit)$risk, 3), 0.217)
})

test_that("numbering in creation order keeps the same partition", {
  fit2 <- mchaid(Survived ~ Class + Sex + Age, data = tt, weights = Freq, minnode = 30, minsplit = 60, renumber = FALSE)
  k <- !is.na(fit$node)
  expect_equal(nrow(unique(cbind(fit$node[k], fit2$node[k]))), 7L)
})

test_that("the test statistic of each split is the one of e(splitchi) in Stata", {
  expect_equal(round(c(fit$splitstat[1, 1], fit$splitstat[1, 2], fit$splitstat[5, 2], fit$splitstat[2, 3]), 3),
               c(434.469, 27.443, 142.727, 22.058))
  expect_true(is.na(fit$splitstat[1, 3]))
})

test_that("predict, classification and importance work", {
  expect_equal(predict(fit, data.frame(Class = "1st", Sex = "Female", Age = "Adult")), 5L)
  cl <- classification(fit)
  expect_equal(cl$N_correct, 1724)
  set.seed(2)
  imp <- importance(fit, nrep = 3)
  expect_equal(dim(imp), c(2L, 3L))
})

test_that("missing values and an ordered response are accepted", {
  set.seed(3)
  d <- data.frame(y = factor(sample(1:4, 400, TRUE), ordered = TRUE), a = sample(c(1:3, NA), 400, TRUE),
                  b = factor(sample(letters[1:3], 400, TRUE)))
  d$y[d$b == "a" & d$a %in% 1] <- 4
  f3 <- mchaid(y ~ a + b, d, missing = TRUE, minnode = 20, minsplit = 40)
  expect_s3_class(f3, "mchaid")
  expect_true(f3$dvordered)
})

test_that("numeric variables with value labels use the labels in the texts", {
  expect_identical(fl$predictors$g$labels, c("low", "mid", "high"))
  expect_identical(fl$predictors$h$labels, c("1", "2"))
  expect_identical(fc$predictors$g$labels, c("low", "mid", "high"))
})

test_that("asnetCoin() converts the tree of mchaid to a network", {
  net <- asnetCoin(fit, build = FALSE)
  expect_equal(nrow(net$nodes), 11L)
  expect_equal(nrow(net$links), 10L)
  expect_equal(sort(net$nodes$type), sort(c("root", rep("split", 3), rep("node", 7))))
  expect_equal(sum(net$nodes$n[net$nodes$type == "node"]), 2201)
})

test_that("asnetCoin() marks the forced splits", {
  an <- asnetCoin(f2l, build = FALSE)
  expect_identical(sum(an$nodes$forced), sum(an$nodes$type != "node" & an$nodes$variable %in% c("Sex", "Age")))
  expect_true(any(an$nodes$forced))
})

## ---- exhaustive CHAID

## four categories with clearly different responses, and two more that add nothing
four <- local({
  set.seed(21)
  d <- data.frame(x = factor(rep(letters[1:4], each = 200)))
  d$y <- factor(vapply(as.integer(d$x), function(i) sample(1:4, 1, prob = replace(rep(1, 4), i, 7)), 1L))
  d
})

test_that("exhaustive CHAID keeps the best partition, not the last one of two groups", {
  f <- mchaid(y ~ x, four, minnode = 20, minsplit = 40, maxbranch = 1, exhaust = TRUE)
  expect_equal(f$N_clusters, 4L)
  ## two categories with the same response are joined: three groups are better than two or four
  d <- four
  d$x <- factor(ifelse(d$x %in% c("a", "b"), sample(c("a", "b"), nrow(d), TRUE), as.character(d$x)))
  d$y[d$x %in% c("a", "b")] <- factor(sample(1:2, sum(d$x %in% c("a", "b")), TRUE), levels = 1:4)
  f <- mchaid(y ~ x, d, minnode = 20, minsplit = 40, maxbranch = 1, exhaust = TRUE)
  expect_identical(mchaid_node_labels(f, FALSE), c("x in {a, b}", "x = c", "x = d"))
  ## the multiplier is that of the pairs compared from the four categories, C (C^2 - 1) / 6 = 10
  raw <- mchaid:::.lr_table(rowsum(diag(4)[as.integer(d$y), ], c(1, 1, 2, 3)[as.integer(d$x)]))[1]
  expect_equal(f$splitp[1, 1], raw * 10)
})

## with many unordered categories (15 or more) the multiplier of Biggs et al. does not hold the error at its nominal
## level (see ?mchaid): this checks a moderate number
test_that("exhaustive CHAID is adjusted for the number of categories", {
  set.seed(22)
  split <- replicate(200, {
    d <- data.frame(y = factor(sample(0:1, 600, TRUE)), x = factor(sample(1:6, 600, TRUE)))
    mchaid(y ~ x, d, minnode = 10, minsplit = 20, maxbranch = 1, exhaust = TRUE)$N_clusters > 1L
  })
  expect_lte(mean(split), 0.07)
})

## ---- formula

test_that("variables removed with '-' are not splitting variables", {
  d <- data.frame(y = factor(rep(0:1, 200)), a = rep(1:2, each = 200), z = rep(0:1, 200), w = 1)
  used <- function(formula, ...) names(mchaid(formula, d, minnode = 20, minsplit = 40, ...)$predictors)
  expect_identical(used(y ~ . - z - w), "a")
  expect_identical(used(y ~ . - z, weights = w), "a")
  expect_identical(used(y ~ a + z - z), "a")
  expect_identical(used(y ~ . - z - w, unordered = "z"), c("z", "a"))   # asked for in 'unordered'
  expect_error(used(y ~ a - a), "No independent variables")
})
