source("R/races.R")
# For a fixed bandwidth, a local linear fit uses moments through x^2.
# Bias correction subtracts the fitted x^2 intercept times the quadratic slope.
ids <- unique(women$MunCode)
side <- function(d, h, b) {
  x <- d$Margin
  y <- d$Gender.Gap
  moments <- function(width) {
    w <- pmax(1 - abs(x) / width, 0)
    mat <- w * cbind(1, x, x^2, x^3, x^4, y, y * x, y * x^2)
    total <- colSums(mat)
    dropped <- rowsum(mat, factor(d$MunCode, levels = ids))
    result <- matrix(total, nrow = length(ids) + 1, ncol = 8, byrow = TRUE)
    i <- match(rownames(dropped), as.character(ids)) + 1
    result[i, ] <- result[i, ] - dropped
    result
  }
  linear <- moments(h)
  quad <- moments(b)
  vapply(seq_len(nrow(linear)), function(i) {
    a <- linear[i, ]
    q <- quad[i, ]
    intercept <- solve(matrix(a[c(1, 2, 2, 3)], 2), cbind(a[6:7], a[3:4]))[1, ]
    curvature <- solve(matrix(q[c(1, 2, 3, 2, 3, 4, 3, 4, 5)], 3), q[6:8])[3]
    intercept[1] - intercept[2] * curvature
  }, numeric(1))
}
jack <- function(d) {
  d <- subset(d, !is.na(Gender.Gap))
  fit <- rdrobust(d$Gender.Gap, d$Margin)
  h <- fit$bws[1, 1]
  b <- fit$bws[2, 1]
  est <- side(subset(d, Margin > 0), h, b) - side(subset(d, Margin < 0), h, b)
  stopifnot(abs(est[1] - fit$coef[3]) < 1e-8)
  for (i in head(order(abs(est[-1] - est[1]), decreasing = TRUE), 3)) {
    s <- subset(d, MunCode != ids[i])
    refit <- rdrobust(s$Gender.Gap, s$Margin, h = h, b = b)
    stopifnot(abs(est[i + 1] - refit$coef[3]) < 1e-8)
  }
  est
}
w <- jack(women)
m <- jack(men)
summarize <- function(v) {
  g <- length(ids)
  se <- sd(v[-1]) * (g - 1) / sqrt(g)
  data.frame(estimate = v[1], se, low = v[1] - qnorm(.975) * se, high = v[1] + qnorm(.975) * se, p = 2 * pnorm(-abs(v[1]) / se), min_delete = min(v[-1]), max_delete = max(v[-1]))
}
out <- rbind(women = summarize(w), men = summarize(m), difference = summarize(w - m))
print(out)
write.csv(out, "findings/f012_direct_test/results.csv")
