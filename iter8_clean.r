library(dplyr)
library(ggplot2)
library(splines)
library(nlme)
library(lubridate)
#library(emmeans)
library(tidyr)
#library(minpack.lm)
library(effects)
library(corrplot)
library(gplots)
library(latticeExtra) 

#######

#source(file = "preproc_v4.r")
load("data.rdata")

datescale <- function( datez) {
  min_d <- min(datez)
  max_d <- max(datez)
  span  <- max_d - min_d
  
  datez <- (datez - min_d) / span * 99 + 1
  return(datez)
}

load("pred_temps.rdata")
preds <- preds %>%
  mutate( date =  as.Date(day_in_year, origin = paste0(years,"-01-01")),
          gluetime = ymd_h(paste(date, hour))) %>%
  left_join( y = temps_xtra %>% select(temp, datetim), by = c("gluetime" = "datetim")) %>%
  mutate( pred = ifelse(is.na(temp) == TRUE, pred, temp)) %>%
  select( gluetime, pred)

# preds$gluetime[preds$gluetime %in% temps_xtra$datetim]

d <- data %>%
  group_by( start_time_fac) %>%
  #REDUCTION!!
  mutate( chnk = ceiling(row_number()/1)) %>%
  group_by( start_time_fac, chnk) %>%
  mutate( speed = mean(speed),
          # Windsorizing
          speed = ifelse( speed  > 13, 13, speed),
          speed = ifelse( speed  < 2, 2, speed),
          hr_lead_18 = mean(hr_lead_18),
          cad = mean(cad)) %>%  # STATE CHANGE
  filter(actual_run == TRUE,
         is.na(speed) == FALSE,
         # redundant due to windsorizing
         speed < 13,
         speed > 2,
         start_time_fac != "1513430033",
         hr_lead_18 > 106
         ) 

d$start_time_scaled <- datescale(d$start_time) # doesnt work with mutate?

d <- d %>%
  ungroup %>%
  mutate(
           #start_time_scaled = datescale(start_time)
           ,year             = year(start_time_dat) %>% as.factor
           ,speed_scaled    = (speed - 2.006667) / (12.99667 - 2.006667)
           ,speed_cent = speed - mean(speed)
           ,start_time_cent = start_time_scaled - mean( start_time_scaled)
           ,lincomb = speed * 10 + start_time_scaled
         )

set.seed(123457)
grs <- unique( d$start_time_fac)
grs <- grs[ sample(1:length(grs) 
                   #,size = 80
                   )]

e <- d %>%
  group_by(start_time_fac, chnk)  %>%
  filter( start_time_fac %in% grs) %>%
  slice(1) %>%
  as.data.frame %>%
  group_by( start_time_fac) %>%
  mutate(time_rank = (time_num - first(time_num)) / 30,
         gluetime = round_date(start_time_dat, unit = "hours")) %>%
  left_join(y = preds, by = c("gluetime")) %>%
  rename( temp = "pred" ) %>%
  ungroup() 


mod_speedcorr <- lm(speed ~ ns(start_time_scaled,df=20), e)

#mod_speedcorr %>% effects::predictorEffects() %>% plot


e <- e %>%
  # Regularizing the speeds, requires the model
  mutate(
    speed_mean = predict(mod_speedcorr)
    ,speed_corr = speed - speed_mean
  )

# # Nice plot for all data with or without facet
# #  to note, linear shape may be inferred between speeds 4 & 11 kmph
# e %>%
#   ggplot(aes(x = speed, y = hr_lead_18, group = start_time_fac)) +
#   theme_bw() +
#   geom_point(alpha = .1, shape = 20) +
#   geom_line(alpha=.05,size=.1) +
#   geom_smooth( mapping=aes(group=NA),color="salmon4",se=FALSE) +
#   facet_grid(rows="year")

# # Matrix notation & interaction visualization
# # https://stats.stackexchange.com/questions/415635/why-is-the-interaction-term-defined-by-multiplying-the-ivs
# m <- matrix( c( 1,2,3,4,5,6,7,
#            10,20,30,40,5,6,7),
#         ncol = 2,
#         byrow = FALSE)
# m <- cbind(m, m[,1]*m[,2])
# plot(m[,c(1,3)])
# plot(m[,c(2,3)])

# levelplot(hr_lead_18 ~ speed_corr * start_time_scaled, e,
#           panel = panel.levelplot.points, cex = .2
# ) +
#   layer_(panel.2dsmoother(..., n = 100))

# with(e, ci2d(speed,start_time_scaled, nbins=100))
#  # 4; 9.5 (is) jó cutoffok
# with(e, ci2d(speed_corr,start_time_scaled, nbins=100))
# quantile( e$speed_corr, probs = c(.05,.95)) # vagy -2.25; 2
# quantile( e$time_rank, probs = c(.05,.95))  # vagy 2; 115

# # Gyakorlatilag ugyanolyan az átszerkesztett speedet használni prediktorként
# summary(lm( hr_lead_18 ~ bs(speed_corr,df=3) * ns(start_time_scaled,df=40), e))
# summary(lm( hr_lead_18 ~ bs(speed,df=3) * ns(start_time_scaled,df=40), e))

# # Visualizing base vectors (not restricted for bs()
# bs( e$speed, df = 3 ,Boundary.knots = c(4,9.5)
#     ) %>% 
#   as.data.frame() %>% 
#   .[,1] %>% 
#   plot(e$speed,.)



part <- 6
len  <- floor(nrow(e)/part) 
e$part <- part
for (i in 1:part) {
  e$part[((i-1)*len+1):(i*len)] <- i
}
e$part <- as.factor(e$part)

save( e, file = "d_as_in_data.rdata")

knot <- e %>%
  group_by( part) %>%
  slice(1) %>%
  select( start_time_scaled) %>%
  .$start_time_scaled

# https://stats.stackexchange.com/questions/70961/is-there-a-problem-with-multicollinearity-and-for-splines-regression


cbind( e$speed_corr %>% ns(., df = 2) ,
       e$start_time_cent %>% ns(., df= 26, Boundary.knots = c(-52,42))
       )%>% 
  ppcor::pcor() %>% 
  .$estimate %>% 
  corrplot::corrplot()

form <- paste(knot,collapse=",") %>%
  paste( "c(", ., ")") %>%
  paste("hr_lead_18 ~  bs( speed_cent, df = 3) + bs( start_time_scaled, knots =", 
        ., 
        ", Boundary.knots = c(1,100)) + ns( time_rank, df = 4, Boundary.knots = c(2, 115))" 
  ) %>%
  as.formula(.)


mod_gls <- lme(  hr_lead_18 ~ 
                     ns(speed_corr, df = 2 
                        ,Boundary.knots = c(-2.25,2)
                        ) 
                    + ns(start_time_cent, df = 26 
                       ,Boundary.knots = c(-52, 42)) 
                   * log(speed) 
                   + ns(time_rank, df = 3
                        ,Boundary.knots = c(2, 115)
                        )
            ,e
            ,random = ~ 1 + ns(speed,df=2)
            |start_time_fac
            ,correlation = corARMA(p = 1
                                    , q = 0
                                    , form = ~ time_rank|start_time_fac
                                    , value = c(.8)
                                    )
            # # varExp, Power gets '0' estimate (eg. per year)
            # ,weights = varExp( form = ~ fitted(.)|year )
            ,control=lmeControl(opt='optim',optimMethod = "SANN")
            ,na.action = "na.omit"                   
           )
beepr::beep()

anova(mod_gls)

rcompanion::nagelkerke( mod_gls)
summary(mod_gls)
car::vif(mod_gls)
mod_gls$modelStruct$corStruct
mod_gls$modelStruct$varStruct
BIC(mod_gls) # 191746
#car::vif(mod)
par(mfcol=c(2,2))
acf(residuals(mod_gls))
acf(resid(mod_gls,type="normalized"))
pacf(residuals(mod_gls))
pacf(resid(mod_gls,type="normalized"))
par(mfcol=c(1,1))

e$res <- NA
e$res <- e$hr_lead_18 - predict(mod_gls,newdata=e,na.action = "na.pass")

# e %>% 
#   ungroup %>%
#   select( hr, speed, cad, dist,time_num, hr_lead_18, start_time, chnk, start_time_scaled,
#           interact, res, time_rank,temp) %>%
#   cor %>%
#   corrplot

save(e, file = "iter8.rdata")

# plot(mod_gls)
# plot(mod_gls, resid(., type = "p") ~ speed, abline = 0)
# plot(mod_gls, resid(., type = "p") ~ temp, abline = 0)
# plot(mod_gls, resid(., type = "p") ~ speed|year, abline = 0)
# plot(mod_gls, resid(., type = "p") ~ time_rank|year, abline = 0)
# plot(mod_gls, resid(., type = "p") ~ cad, abline = 0)
plot(mod_gls, resid(., type = "p") ~ start_time_scaled, abline = 0)
# plot(mod_gls, resid(., type = "p") ~ start_time_scaled|speed_binned, abline = 0)
#qqnorm(mod_gls, abline = c(0,1))
#mod_gls %>% ranef %>% plot
#mod_gls %>% ranef %>% .[,1] %>% ggpubr::ggqqplot()
#mod_gls %>% predictorEffects(partial.residuals = TRUE) %>% plot
#mod_gls %>% predictorEffects() %>% plot
# mod_gls %>% predictorEffects() %>% .$start_time %>% plot()
mod_gls %>% predictorEffects() %>% .$speed %>% plot()


r <- mod_gls %>% 
  ranef %>% 
  abs %>%
  mutate(all_ranef =  rowSums( across()),
         sm = ifelse( all_ranef == min(all_ranef,na.rm=TRUE),T,F)) %>% 
  filter( sm == TRUE) %>% 
  rownames

pr <- expand.grid( #sp_ave = seq( 2,13,.01),
                   speed  = seq( 2,12,.1),
                   start_time_scaled = seq(0,100,by = 2.5),
                   #year = unique(e$year),
                   start_time_fac = r,
                   cad = 80,
                   time_rank = 50,
                   temp = 20
                   ) %>%
        mutate( year = (start_time_scaled/100*12+2010)%>%round %>%as.factor
                ,speed_scaled = (speed - 2.006667) / (12.99667 - 2.006667)
                , speed.90 = speed
                , speed_cent = speed - mean(e$speed)
                , start_time_cent = start_time_scaled - mean( start_time_scaled)
                ,int_a = speed_scaled + (start_time_scaled-1)/100
                ,int_b = 1 - speed_scaled + (start_time_scaled-1)/100
                ,speed_mean = predict(mod_speedcorr, newdata = .)
                ,speed_corr = speed - speed_mean
                ,lincomb = speed * 10 + start_time_scaled
        ) %>%
  filter( year != "2014")

pr$pr <- predict(mod_gls, newdata = pr)

pr %>%
  filter( start_time_scaled %in% c(5,25,45,85,100)) %>%
    ggplot(aes(x = speed, y = pr, group = year, color = year)) +
      theme_bw() +
      geom_line( size = 1.5) +
      scale_x_continuous(limits=c(4,13)) +
      scale_y_continuous(limits=c(140,190))


pr %>%
  ggplot(aes(x = start_time_scaled, y = pr, group = speed, color = speed)) +
  theme_bw() +
  geom_point( alpha=1, size = 2) +
  scale_y_continuous(limits=c(140,190))


pr$pr2 <- predict(mod, newdata = pr)

plot(pr$pr,pr$pr2)
abline(a=0,b=1,col="red")

pr %>%
  ggplot(aes(x = speed, y = pr2, group = year, color = year)) +
  geom_line()