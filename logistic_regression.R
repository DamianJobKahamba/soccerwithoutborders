# Logistic regression on the SYNTHETIC sample data in this folder.
# Run from this folder:  Rscript logistic_regression.R
d <- read.csv("mock_data.csv", stringsAsFactors = TRUE)
d$hub <- relevel(d$hub, ref = "Hub A")
d$gender <- relevel(d$gender, ref = "Girls")
d$language <- relevel(d$language, ref = "Spanish")
d$program <- relevel(d$program, ref = "Soccer")
fit <- glm(retained_12m ~ hub + gender + language + program + scale(age_entry) + scale(sessions_60d), data = d, family = binomial)
print(summary(fit))
print(round(exp(cbind(OR = coef(fit), confint.default(fit))), 3))
# Discrimination (AUC) without extra packages:
p <- predict(fit, type = "response")
r <- rank(p); n1 <- sum(d$retained_12m == 1); n0 <- sum(d$retained_12m == 0)
cat("AUC:", round((sum(r[d$retained_12m == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0), 3), "\n")
