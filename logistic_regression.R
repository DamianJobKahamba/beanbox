# Logistic regression on the SYNTHETIC sample data in this folder.
# Run from this folder:  Rscript logistic_regression.R
d <- read.csv("mock_data.csv", stringsAsFactors = TRUE)
d$roast <- relevel(d$roast, ref = "Light")
d$cadence <- relevel(d$cadence, ref = "Weekly")
d$acquisition <- relevel(d$acquisition, ref = "Discount code")
d$grind <- relevel(d$grind, ref = "Whole bean")
fit <- glm(cancelled_after_box2 ~ roast + cadence + acquisition + grind + scale(rating) + scale(delay_days) + scale(first_order), data = d, family = binomial)
print(summary(fit))
print(round(exp(cbind(OR = coef(fit), confint.default(fit))), 3))
# Discrimination (AUC) without extra packages:
p <- predict(fit, type = "response")
r <- rank(p); n1 <- sum(d$cancelled_after_box2 == 1); n0 <- sum(d$cancelled_after_box2 == 0)
cat("AUC:", round((sum(r[d$cancelled_after_box2 == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0), 3), "\n")
