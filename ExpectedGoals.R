# ExpectedGoals.R
#
# Purpose: build an expected goals model off of 2025-2026 regular season shooting data
# for use in the ShotChartGenerator for player/team shooting data analysis.
source("CleanShotData.R")
library(tidyverse)

full_data <- shootingData_withNonSOG |>
  rowwise() |>
  mutate(gameStatus = deriveGameStatus(situationCode, isHomeTeam),
         shotType = coalesce(shotType, "unknown"))

set.seed(11132026)
split_num <- floor(0.8 * nrow(full_data))

partition <- sample(seq_len(nrow(full_data)), size = split_num)

train <- full_data[partition,]
test <- full_data[-partition,]

logit.model <- glm(as.factor(isGoal) ~ shotDistance * shotAngle * relevel(as.factor(gameStatus), ref = "EV")  + relevel(as.factor(shotType), ref = "wrist"), 
                   data = train,
                   family = "binomial")
summary(logit.model)

predicted_outcomes <- predict(logit.model, newdata = test, type = "response")
prediction_errors <- abs(test$isGoal - predicted_outcomes)
sum(prediction_errors, na.rm = TRUE) / length(prediction_errors)

xG.model <- glm(as.factor(isGoal) ~ shotDistance * shotAngle * relevel(as.factor(gameStatus), ref = "EV")  + relevel(as.factor(shotType), ref = "wrist"), 
                   data = full_data,
                   family = "binomial")
summary(xG.model)

full_data$xG <- round(predict(final.model, newdata = full_data, type = "response"), 2)

save(xG.model, file = "cache/xG.RData")