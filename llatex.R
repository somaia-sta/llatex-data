so<-read.csv("llatex.csv",header=T,sep=";")
so
dim(so)
names(so)
str(so)
summary(so)

model <- lm(price ~ area + bedrooms + bathrooms + stories + parking, data = so)
model
cor(so[, c("price", "area", "bedrooms", "bathrooms", "stories", "parking")])


par(mfrow = c(2, 2))
plot(model)

library(car)
vif(model)

summary(model)


model2 <- lm(price ~ area + bedrooms + bathrooms + stories +
               mainroad + guestroom + basement + hotwaterheating +
               airconditioning + parking + prefarea + furnishingstatus,
             data = so)

summary(model2)
par(mfrow = c(2, 2))
plot(model2)

summary(model2)$coefficients



library(xtable)


xtable(summary(model2))
cooks <- cooks.distance(model2)
sort(cooks, decreasing = TRUE)[1:10]


so_5 <- so[-5, ]
model3 <- lm(price ~ area + bedrooms + bathrooms +
               stories + mainroad + guestroom + basement +
               hotwaterheating + airconditioning + parking +
               prefarea + furnishingstatus,
             data = so_5)
summary(model2)
summary(model3)
