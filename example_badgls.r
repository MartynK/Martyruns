library(dplyr)
library(nlme)
library(splines)

data <- data.frame( x = 1:100,
                    y = rnorm(100,sqrt(1:100),1:100/100))

plot(data$x,data$y)

mod <- gls( y ~ ns(x, df = 3), data,
            weights = varExp())

summary(mod)

plot(mod)

predict(mod)

predict(mod, newdata = data.frame(x=5))

