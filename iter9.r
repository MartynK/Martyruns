library(GGally)
library(splines)
library(nlme)
library(dplyr)
library(lubridate)
library(lme4)

load("d_as_in_data.rdata")

# set.seed(12345)
# f <- e[ sample(1:nrow(e),100000),]

e_bu <- e

e <- e %>%
        filter( is.na( hr) == FALSE,
                hr > 100,
                is.na( dist.90) == FALSE,
                is.na( start_time_scaled) == FALSE,
                is.na( time_rank) == FALSE,
                start_time_fac != unique(e$start_time_fac)[349]
                )


KNOTNO <- 29
knots <- rep( 0, KNOTNO)
for( i in 1:KNOTNO) {
   knots[i] <- i / ( 1 + KNOTNO)
}
knots <- quantile(e$start_time_scaled, probs = knots)

mod_interact <- lmer( hr ~
                     + ns( dist.90, df = 1, Boundary.knots=c(125,240))
                     * ns( start_time_scaled, knots = knots)
                     + ns( time_rank, df = 3, Boundary.knots=c(2,115))
                     + (1)
                     + (time_rank || start_time_fac)
                     #+ (speed | start_time_fac)
                     , e
                     , na.action = "na.omit"
                     , control = lmerControl(optimizer='bobyqa')
)

save(mod_interact, file = "finalmodel.rdata")

anova(mod_interact)
BIC(mod_interact) # 6830902 # 6790494
mod_interact %>% ranef %>%   plot 
plot(mod_interact %>% ranef %>% .[,1] , mod_interact %>% ranef %>% .[,2] )
mod_interact %>% ranef %>% .[,1] %>% ggpubr::ggqqplot()
mod_interact %>% ranef %>% .[,2] %>% ggpubr::ggqqplot()

#mod1 <- mod_interact

#sjPlot::plot_model( mod_interact)

car::vif( mod_interact)

par(mfcol=c(2,2))
acf(residuals(mod_interact))
acf(resid(mod_interact,type="normalized"))
pacf(residuals(mod_interact))
pacf(resid(mod_interact,type="normalized"))
par(mfcol=c(1,1))

plot(mod_interact, resid(., type = "p") ~ speed, abline = 0)

#mod_interact %>% effects::predictorEffects() %>% plot

e$hr_pred <- predict(mod_interact)
e$hr_pred_pop <- predict(mod_interact, 
                         allow.new.levels = TRUE, 
                         newdata = e %>% mutate(start_time_fac = factor("a")))
e$resid <- resid( mod_interact)
e$resid_pop <- e$hr - e$hr_pred_pop

cor(e$hr,e$hr_pred)
cor(e$hr,e$hr_pred_pop)
cor(e$hr_pred_pop,e$hr_pred)

pr <- expand.grid( #sp_ave = seq( 2,13,.01),
  speed  = seq( 4,12,.1),
  start_time_scaled = seq(0,100,by = 1),
  start_time_fac = factor("a"),
  time_rank = 50
) %>%
  mutate( year = (start_time_scaled/100*12+2010)%>%round %>%as.factor
          , dist.90 = speed * 1000 / 40
  )

pr$pr_interaction0 <- predict(mod_interact, newdata = pr, allow.new.levels = TRUE)


pr$date_norm <- min(e$start_time_dat) + 
  difftime(max(e$start_time_dat), min(e$start_time_dat)) * pr$start_time_scaled * .01


dens <- MASS::kde2d(e$speed,e$start_time_scaled, n = 100, 
                    h =c(2,1)) 
image(dens)
dens$z %>% hist(breaks = 50)

assign_dens <- function( sp, tim, dens.) {
  
  dens.$z[
    which(dens$x >= sp )[1],
    which(dens$y >= tim )[1]
  ]
  
}

pr$dens <- 0
tr.volume. <-  colSums(dens$x * dens$z)
pr$tr.volume <- 0
for (i in 1:nrow(pr)) {
  pr$dens[i] <- assign_dens(pr$speed[i], pr$start_time_scaled[i], dens) * 100
  pr$tr.volume[i] <- tr.volume.[pr$start_time_scaled[i]+1] 
}
#pr$dens[pr$dens < .01] <- 0



pr %>% 
  ggplot( aes( x = date_norm, 
               y = speed, 
               color = dens)) + 
    geom_point()


pr %>%
  # dates hand picked by density (one per year)
  filter( start_time_scaled %in% c(2,9,19,24,45,50,61,65,77,84,92,99)) %>%
# was too much, removed every  second one
  filter( start_time_scaled %in% c(2,19,45,61,77,92,99)) %>%
  ggplot(aes(x = speed, y = pr_interaction0, group = year, color = year)) +
  theme_bw() +
  geom_line( size = 1.5) +
  scale_x_continuous(limits=c(4,13)) +
  scale_y_continuous(limits=c(140,190))


pr %>%
  filter( dens > .1) %>%
  ggplot(aes(x = date_norm, y = pr_interaction0, group = speed, 
              color = speed, fill = speed, alpha = dens)) +
  theme_bw() +
  geom_point( shape=19) +
  geom_point( data = pr, alpha = .1, size = .3) +
  geom_line( data = pr %>% filter(speed==6), 
             color = "blue",
             size = 1,
             alpha = 1) +
  geom_line( data = pr %>% filter(speed==9), 
             color = "red",
             size = 1,
             alpha = 1) +
  scale_y_continuous(limits=c(100,200)) +
  scale_x_datetime( breaks = "1 year", 
                    minor_breaks = "6 months",
                    date_labels = "%Y")
  # geom_point( mapping = aes( y = hr_lead_18), 
  #             data = e[sample( 1:nrow(e), 50000),], 
  #             size = .1, color = "red", alpha = .05)
  

with(pr%>% filter(speed==12),plot(pr_interaction0,lead(tr.volume,n=2)))
with(pr%>% filter(speed==12),cor.test(pr_interaction0,lead(tr.volume,n=2)))

with(pr%>% filter(speed==4),plot(pr_interaction0,lead(tr.volume,n=1)))
with(pr%>% filter(speed==4),cor.test(pr_interaction0,lead(tr.volume,n=1)))

r <- ranef(mod_interact) %>%
       mutate(start_time_fac = rownames(.)) 

colnames(r)[2] <- "ranef_speed"

e <- e %>%
  left_join(., y = r, by = "start_time_fac")



facno <- unique( e$start_time_fac)[300]

e %>%
  filter( start_time_fac == facno) %>%
  ggplot( aes( x = Time, y = hr)) +
    theme_bw() +
    geom_line(mapping = aes( color = speed), size = 1.3) +
    geom_line( mapping = aes( y = hr_pred)
               , color = "salmon"
               , size = 1.2
               ) +
  geom_line( mapping = aes( y = hr_pred_pop)
             , color = "pink"
             , size = 1.1)



e %>%
  ggplot( aes( x = hr, y = hr_pred_pop)) +
    theme_bw() +
    geom_point(size = 1, alpha = .005) +
    scale_x_continuous(limits = c(100,215)) +
    scale_y_continuous(limits = c(100,215)) +
    geom_abline(intercept = 0, slope = 1, color = "salmon4") +
    geom_point(mapping= aes(y = hr_pred), 
               size = 1, alpha = .005, color = "red")
  
e[sample(1:nrow(e),size=10000),] %>%
  ggplot(aes( x = resid, y = resid_pop)) +
  geom_point()


e[sample(1:nrow(e),size=10000),] %>%
  ggplot( aes( x = start_time_scaled, 
               y = resid_pop,
               color = hr,
               fill = hr)) +
  theme_bw() +
  geom_point( alpha = .01, size = .73) +
  geom_smooth(size = .5) +
  scale_y_continuous( limits = c(-65,65))

