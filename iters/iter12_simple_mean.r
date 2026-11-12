
library(splines)
library(dplyr)
library(ggplot2)

load(here::here("d_as_in_data.rdata"))
dat <- e

# Define the tricube weighting function
tricube_mod <- function(x) {
  weight <- (1 - abs(x)^3)^3
  ifelse(weight < 0.1, 0.1, weight)
}
Tricube_mod <- Vectorize(tricube_mod)

# trim @ 280 m/90 sec = 11.2 kmph
quantile( dat$dist.90, na.rm = TRUE, probs = c(.75,.90,.95,.99))


dat <- dat %>%
  mutate(dist.90t = ifelse( dist.90 > 280, 280, dist.90)
         ) %>%
  mutate(group = ceiling(dist/500)) %>%
  group_by( start_time_fac,group) %>%
  mutate(
         mean_hr = mean(hr),
         mean_speed = mean(speed) #NOT CORRECT
         )

set.seed(1234)
dat_small <- sample(1:nrow(dat), 80000) %>% sort %>% dat[.,]
rm(e)


mod <- lm( mean_hr ~ ns(mean_speed, df = 1) + ns(start_time_scaled, df=20),
           dat_small)

mod %>% effects::predictorEffects() %>% plot

