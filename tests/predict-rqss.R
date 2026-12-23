library(quantreg)
set.seed(9)
d <- data.frame(x = runif(100), y = rnorm(100))
fit <- rqss(y ~ qss(x, lambda = .1), data = d)
V <- as.matrix(summary(fit, cov = TRUE)$V)
for (x in list(.5, c(.7, .2, .7, .4))) {
    nd <- data.frame(x = x)
    X <- cbind(1, as.matrix(predict(fit$qss[[1]], newdata = nd)$D))
    se <- sqrt(diag(X %*% V %*% t(X)))
    pred <- predict(fit, nd, interval = "confidence", level = .9)
    half <- qnorm(.95) * se
    stopifnot(isTRUE(all.equal(unname(pred[, 2]), unname(pred[, 1] - half))),
              isTRUE(all.equal(unname(pred[, 3]), unname(pred[, 1] + half))))
}
