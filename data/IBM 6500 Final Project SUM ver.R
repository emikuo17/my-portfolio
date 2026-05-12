
data <- Survey_Data_Clean_2_

data$time_limit <- factor(data$time_limit, levels=c("No", "Yes"))
data$discount_offer <- factor(data$discount_offer, levels=c(20, 40))


manova_model <- manova(
  cbind(buying_intention, perc_deal_value) ~
    time_limit * discount_offer, data = data)
summary(manova_model, test = "Wilks")

mancova_model <- manova(
  cbind(buying_intention, perc_deal_value) ~
    time_limit * discount_offer + self_control + perc_credibility, data = data)
summary(mancova_model, test = "Wilks")


model_a <- lm(time_pressure ~ time_limit, data = data)
summary(model_a)


model_b <- lm(buying_intention ~ time_limit + time_pressure, data = data)
summary(model_b)

