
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
  mutate(dist.90t = ifelse( dist.90 > 280, 280, dist.90))

set.seed(1234)
dat_small <- sample(1:nrow(dat), 80000) %>% sort %>% dat[.,]
rm(e)


WINDOW.FROM = 65
WINDOW.TO = 85


knots_n <- 3
knots_det <- 2
eq_knots <- seq(0,100,length.out = knots_n+2) %>% .[2:(length(.)-1)] 
form <- paste( "hr_lead_18 ~ ns( dist.90t, df = 3) * ns( start_time_scaled, knots = c(",
                 paste(eq_knots,collapse=","),
               "))") %>%
         as.formula
mod <- lm(  form
           , dat_small #%>% filter( start_time_scaled > 50) 
           )

# dat_small$pr_simp <- predict(mod, newdata = dat_small)
# dat_small$res <- dat_small$hr_lead_18 - dat_small$pr_simp
dat_small$wght <- Tricube_mod((dat_small$start_time_scaled - WINDOW.FROM) /
                                (WINDOW.TO - WINDOW.FROM))


det_knots <-  seq(WINDOW.FROM,WINDOW.TO,
                     length.out = knots_det+2) %>%
                   .[2:(length(.)-1)] %>%
              sort()
det_knots <- c( det_knots , eq_knots) %>% sort


form_det <- paste( "hr_lead_18 ~ ns( dist.90t, df = 3) * ns( start_time_scaled, knots = c(",
               paste(det_knots,collapse=","),
               "))") %>%# + start_time_scaled_wght * dist.90t") %>%
  as.formula

mod_det <- lm(  form_det
                , dat_small 
                , weights = dat_small$wght
)

dat_small$pr_2 <- predict(mod_det, newdata = dat_small)


pr <- expand.grid( dist.90t = c(150,225),
                   start_time_scaled = seq(0,100,length.out=1000))
pr$wght <- Tricube_mod((pr$start_time_scaled - WINDOW.FROM) / (WINDOW.TO - WINDOW.FROM))
pr$start_time_scaled_wght <- pr$start_time_scaled * pr$wght
pr$pr_simp <- predict(mod, newdata = pr)
pr$pr_2    <- predict(mod_det, newdata = pr)

pr %>%
  ggplot( aes( x = start_time_scaled, y = pr_simp)) +
  geom_point() +
  geom_point( mapping = aes( y = pr_2), color = "red") +
  #geom_point( mapping = aes( y = pr_mischung), color = "green") +
  geom_vline(xintercept = WINDOW.FROM) +
  geom_vline(xintercept = WINDOW.TO)





# dat_small$start_time_scaled_wght <- 
#   dat_small$start_time_scaled * dat_small$wght
# # plot(dat_small$start_time_scaled,dat_small$start_time_scaled_wght)
# 
# plot( dat_small$start_time_scaled, dat_small$wght)


# pr %>%
#   ggplot( aes( x = start_time_scaled, y = wght)) +
#   geom_point()

 
summary(mod)
summary(mod_det)

# mod %>% effects::predictorEffects() %>% plot
# mod_det %>% effects::predictorEffects() %>% plot

  
# dat_small %>%
#   ggplot( aes(x = hr_lead_18, y = pr_simp)) +
#     geom_point(alpha = .1) +
#     geom_point( mapping = aes( y = pr_2), color = "red", alpha = .1)


library(mgcv)
mod_gam <- mgcv::gam( hr_lead_18 ~ dist.90t + s(start_time_scaled), data = dat_small)

summary(mod_gam)
plot(mod_gam)
gam.check(mod_gam)


