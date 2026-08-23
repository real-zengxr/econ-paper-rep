# Minimal author-style script used by the integration smoke test.
data <- read.csv("data.csv")
model <- lm(outcome ~ treatment, data = data)
summary(model)
