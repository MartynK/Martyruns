# rabbit hole, starting over...
# Nagelkerke's low with lme?!?

library(GGally)
library(splines)
library(nlme)
library(dplyr)
library(lubridate)

load("d_as_in_data.rdata")

set.seed(12345)
f <- e[ sample(1:nrow(e),25000),]


mod1 <- lm( hr_lead_18 ~ 
              ns( speed, df = 1, Boundary.knots = c(4,11)) 
            * ns( start_time_scaled, df = 26)
            , f)

mod2 <- lm( hr_lead_18 ~ 
              ns( speed, df = 2, Boundary.knots = c(4,11)) 
            * ns( start_time_scaled, df = 26)
            , f)

mod3 <- lm( hr_lead_18 ~ 
              ns( speed, df = 1, Boundary.knots = c(4,11)) 
            * ns( start_time_scaled, df = 36)
            , f)

mod4 <- lm( hr_lead_18 ~ 
              ns( speed, df = 2, Boundary.knots = c(4,11)) 
            * ns( start_time_scaled, df = 36)
            , f) #Aesthetic choice, not doing curvy spline

mod5 <- lme( hr_lead_18 ~ 
              ns( speed, df = 1, Boundary.knots = c(4,11)) 
            * ns( start_time_scaled, df = 36)
            , f
            ,random = ~ 1|start_time_fac)

mod6 <- lme( hr_lead_18 ~ 
               ns( speed, df = 1, Boundary.knots = c(4,11)) 
             * ns( start_time_scaled, df = 36)
             , f
             ,random = ~ 1 + speed|start_time_fac)

mod7 <- lme( hr_lead_18 ~ 
               ns( speed, df = 1, Boundary.knots = c(4,11)) 
             * ns( start_time_scaled, df = 36)
             , f
             ,random = ~ 1 + speed|start_time_fac
             ,correlation = corARMA( p= 1, q = 0, 
                                     form = ~ time_rank|start_time_fac))

mod8 <- gls( hr_lead_18 ~ 
               ns( speed, df = 1, Boundary.knots = c(4,11)) 
             * ns( start_time_scaled, df = 36)
             , f
             ,correlation = corARMA( p= 1, q = 0, 
                                     form = ~ time_rank|start_time_fac))

# mod1: standard, simple model
# mod2: smooth hr~speed (multicoll.)
# mod3: greater df for spline
# mod4: greater df for both
# mod5: random intercept model
# mod6: random intercept/spline model
# mod7: AR1 structure for random intercept/spline
# mod8: GLS model with correlation

f$pred1 <- predict(mod1)
f$pred2 <- predict(mod2)
f$pred3 <- predict(mod3)
f$pred4 <- predict(mod4)
f$pred5 <- predict(mod5)
f$pred6 <- predict(mod6)
f$pred7 <- predict(mod7)
f$pred8 <- predict(mod8)

f %>% 
  select( hr_lead_18, pred1, pred2, 
          pred3, pred4, pred5, 
          pred6, pred7, pred8) %>%
  # GGally::
  ggpairs( aes(alpha = .075) 
                   , upper = list( continous = wrap( "cor",size = 2))
                   , lower = list(continuous = wrap( "smooth", se = FALSE, 
                                                     method = "loess", 
                                                     color = "salmon4"))
                   ) +
  theme_bw()


# Conclusion: go ahead with 'simple' lm() model, get the 'df' right and then add other terms if reqd.


# For 'df' regarding time it seems the more the merrier (up to 200, which is obviously too much)
# Therefore I'd like to set 'df' as 'one per mesocycle' or 1/2months which may be kind of correct
# this may also mean easy extendability

interval_between <- function(input) {
  # Helper function; interval between .[1] & .[2]
  interval( start = input[1], end = input[2])
}

no_mesocycles <- e %>%
  arrange( start_time_scaled) %>%
  .[c(1,nrow(e)),] %>%
  select(start_time_dat) %>%
  .$start_time_dat %>%
  # passing extremes to helper function
  interval_between() %>%
  as.duration %>%
  as.numeric( "months") %>%
  # 1 mesocycle ~ 3 months # after some more pondering
  `/`(.,3) %>%
  floor()

# fitting models with/wo. interaction seems to be two separate things, without int. would be the rational thing to do
# Will conclude a model both with and wo. interactions

# Next step is the time_in exercise portion; df=4 for both models is fine

load("df_time.rdata")
out_save %>%  
  ungroup %>% 
  filter( df_tim %in% c(4,5), 
          df_interact == 1,
          df_speed == 1) %>% 
  select( df_tim, test_rmse) %>% 
  t.test(test_rmse ~ df_tim, data = .)

# next step; df for temperature
# It is not persuasive enough to include in the model altogether...!

load("df_temp.rdata")
out_save %>%  
  ungroup %>% 
  filter( df_temp %in% c(2,1), 
          df_interact == 0,
          df_speed == 1) %>% 
  select( df_temp, test_rmse) %>% 
  t.test(test_rmse ~ df_temp, data = .)

# while I'M on a roll... distance covered in the last 90 seconds?

# Acceptable proportion of missings (@ the beginning of each time series)
e$dist.90 %>% complete.cases %>% sum
# Boundary.knots at 125;240 m (approx. based on random subset of all obs.)
e$dist.90 %>% quantile(na.rm=TRUE,probs=c(.05,.95))

# df=1 seems a natural choice
load("df_dist90.rdata")
out_save %>%  
  ungroup %>% 
  filter( df_90sec %in% c(0,1), 
          df_interact == 0) %>% 
  select( df_90sec, test_rmse) %>% 
  t.test(test_rmse ~ df_90sec, data = .)

mod_interact <- lme( hr_lead_18 ~
                        ns( speed, df = 1, , Boundary.knots=c(4,11))
                      * ns( start_time_scaled, df = 47)
                      + ns( time_rank, df = 3, Boundary.knots=c(2,115))
                      + ns( dist.90, df = 1, Boundary.knots=c(125,240))
                      , e
                      , random = ~ 1 + speed | start_time_fac
                      , na.action = "na.omit"
                      #, correlation = corr
                      ,control=lmeControl(opt='optim',optimMethod = "SANN")
                      )

plot(mod_interact)
plot(ranef(mod_interact))

mod_interact %>% effects::predictorEffects() %>% plot



anova(mod_nointeract)

summary(mod_nointeract)

mod_nointeract %>% effects::predictorEffects() %>% plot
mod_nointeract %>% effects::predictorEffects(partial.residuals = TRUE) %>% plot

car::vif(mod_nointeract)


mod_interact <- lm( hr_lead_18 ~
                        ns( speed, df = 1, , Boundary.knots=c(4,11))
                      * ns( start_time_scaled, df = 70)
                      + ns( time_rank, df = 4, Boundary.knots=c(2,115))
                      + ns( dist.90, df = 1, Boundary.knots=c(125,240))
                      , e)

plot(mod_interact,1)
plot(mod_interact,2)
plot(mod_interact,3)
plot(mod_interact,4)

anova(mod_interact)

summary(mod_interact)

mod_interact %>% effects::predictorEffects() %>% plot

car::vif(mod_interact)


anova(mod_interact, mod_nointeract)

#### Updating the first table
## There is a distinct contradiction between correlates and 
## the size of residuals... anyway, the 'best' model is best

mod9 <- update( mod_nointeract, data = f)
mod10 <- update( mod_interact, data = f)

f$pred9 <- predict(mod9, newdata = f)
f$pred10 <- predict(mod10, newdata = f)

f %>% 
  select( speed, pred1, pred2, 
          pred3, pred4, pred5, 
          pred6, pred7, pred8, pred9) %>%
  na.omit %>%
  cor(method="kendall") %>%
  corrplot::corrplot

f %>% 
  select( speed, pred1, pred2, 
          pred3, pred4, pred5, 
          pred6, pred7, pred8, pred9) %>%
  na.omit %>%
  # GGally::
  ggpairs( aes(alpha = .075) 
           , upper = list( continous = wrap( "cor",size = 2, 
                                             params = list(method='kendall')))
           , lower = list(continuous = wrap( "smooth", se = FALSE, 
                                             method = "gam", 
                                             color = "salmon4"))
  ) +
  theme_bw()


sum(abs(f$hr_lead_18 - f$pred1) < 
      abs(f$hr_lead_18 - f$pred8), na.rm=TRUE)

mean(abs(f$hr_lead_18 - f$pred1) - 
      abs(f$hr_lead_18 - f$pred8), na.rm=TRUE)

hist(abs(f$hr_lead_18 - f$pred1) - 
       abs(f$hr_lead_18 - f$pred8), breaks = 80)


mean(abs(f$hr_lead_18 - f$pred8) - 
       abs(f$hr_lead_18 - f$pred9), na.rm=TRUE)


# plotting predictions

pr <- expand.grid( #sp_ave = seq( 2,13,.01),
  speed  = seq( 2,12,.1),
  start_time_scaled = seq(0,100,by = 1),
  #start_time_fac = e$start_time_fac %>% unique,
  time_rank = 50
) %>%
  mutate( year = (start_time_scaled/100*12+2010)%>%round %>%as.factor
          , dist.90 = speed * 1000 / 40
  )

pr$pr_nointeraction <- predict(mod_nointeract, newdata = pr, level = 0)
pr$pr_interaction <- predict(mod_interact, newdata = pr, level = 0)



pr %>%
  filter( start_time_scaled %in% c(5,25,45,85,100)) %>%
  ggplot(aes(x = speed, y = pr_interaction, group = year, color = year)) +
  theme_bw() +
  geom_line( size = 1.5) +
  geom_line( size = .75, 
             mapping = aes(y= pr_nointeraction), 
             linetype = "dashed")+ 
  scale_x_continuous(limits=c(4,13)) +
  scale_y_continuous(limits=c(140,190))


pr %>%
  filter( speed > 4) %>%
  ggplot(aes(x = start_time_scaled, y = pr_interaction, group = speed, color = speed)) +
  theme_bw() +
  geom_point( alpha=1, size = 1) +
  scale_y_continuous(limits=c(100,210))

pr %>%
  ggplot(aes(x = pr_interaction, 
             y = pr_nointeraction, group = speed, color = speed)) +
  theme_bw() +
  geom_point( alpha=1, size = 2)
  

f %>% 
  select(where(is.numeric)) %>% 
  na.omit %>%
  cor() %>%
  as.data.frame() %>%
  .[8,] %>%
  View()


# Takes about 4 minutes
pr2 <- expand.grid( #sp_ave = seq( 2,13,.01),
  speed  = seq( 5,12,.1),
  start_time_fac = e$start_time_fac %>% unique %>% sample(., size = 30),
  time_rank = 50
) %>%
  rowwise() %>%
  mutate( 
           dist.90 = speed * 1000 / 40
          , start_time_scaled = e$start_time_scaled[e$start_time_fac == start_time_fac] %>% .[1]
          , year = (start_time_scaled/100*12+2010)%>%round 
  )

pr2$pr_interaction_0 <-  predict(mod_interact, newdata = pr2, level = 0)
pr2$pr_interaction_1 <-  predict(mod_interact, newdata = pr2, level = 1)

pr2 %>%
  ggplot( aes( x = speed, y = pr_interaction_0, 
               group = start_time_fac, color = start_time_scaled)) +
  theme_bw() +
  geom_line(alpha = .8) +
  geom_line( mapping = aes( y = pr_interaction_1), linetype = "dashed", alpha = .25 ) +
  facet_wrap( facets = "year")




