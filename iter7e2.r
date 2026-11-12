library(dplyr)
library(ggplot2)
library(splines)
library(splines2)
library(nlme)
library(lubridate)
library(emmeans)
library(bvls)
library(tidyr)
library(nlstools)
library(minpack.lm)
library(effects)
library(parallel)

#######

#source(file = "preproc_v4.r")
load("data.rdata")
set.seed(12345)


datescale <- function( datez) {
  min_d <- min(datez)
  max_d <- max(datez)
  span  <- max_d - min_d
  
  datez <- (datez - min_d) / span * 100
  return(datez)
}


 d <- data_act %>%
        filter(actual_run == TRUE) %>%
           # .[ sample(1:nrow(data_act), size = 10000) %>% sort()
           #        ,] %>%
        mutate(diff = hr_lead_18_con - hr_con,
               #start_time_scaled = datescale(start_time)
               ) %>%
        filter( diff %>% is.na  == FALSE) %>%
   as.data.frame

data_act %>%
  ggplot(aes(x = start_time_scaled, fill = yr)) +
  theme_bw() +
  geom_histogram(bins=150)



##########
#https://stackoverflow.com/questions/48315268/how-can-i-make-r-using-more-than-1-core-8-available-on-a-ubuntu-rstudio-server

modf <- function() {
  lm( diff ~ 
       ns(speed_con_corr, df = 1)
       + ns( hr_con, df = 2) 
       * ns( start_time_scaled, df = 11)
       #+ ns( time_num_con, df = 2)
       #+ ns( cad_con, df = 2)
       , d
       #,random = ~1|start_time_fac
       #,na.option = "na.omit"
       #,weights=varExp()#form = ~ hr)
       # ,correlation = corARMA(form = ~1|start_time_scaled, #a bit simplistic...
       #                        p=0,q=2
       #                        ,value=c(.385,.137) # based on 10k observations
       #                        )
       #, control = glsControl(opt = "optim",optimMethod = "L-BFGS-B")
  )
}
 
# 17 - no ; 11 - yes
 modf <- function() {
   lme( diff ~ 
          ns( hr_con, df = 1) 
        +  ns(speed_con_corr, df = 2)
        * ns( start_time_scaled, df = 11)
        #+ ns( dist.90, df = 1)
        #+ ns( time_num_con, df = 2)
        #+ ns( cad_con, df = 2)
        , d
        ,random = ~1|start_time_fac
        ,na.action = "na.omit"
        #,weights=varExp()#form = ~ hr)
        ,correlation = corARMA(form = ~1|start_time_fac, #a bit simplistic...
                               p=2,q=2
                               #,value=c(.1)#385,.137) # based on 10k observations
        )
        #, control = glsControl(opt = "optim",optimMethod = "L-BFGS-B")
   )
 }
 

mod <- modf()

anova(mod)

summary(mod)
car::vif(mod)
plot(mod)
mod %>% predictorEffects() %>% plot

# mod %>% ranef %>% plot
dscale <- function(input) {
  out <- c()
  for(i in 1:length(input)) {
    out <- c( out, (as_date(input[i]) - min(d$start_time_dat) %>% as_date) %>% as.numeric / 
                (max(d$start_time_dat) - min(d$start_time_dat)) %>% as.numeric)
  }
  return(out)
}

e <- expand.grid( hr_con = seq(120,190,.2),
                  speed_con_corr = seq(4,12,.1),
                  start_time_scaled = c(
                    dscale( c("2016-01-01","2017-01-01",
                              "2018-01-01","2019-01-01",
                              "2020-01-01","2021-01-01",
                              "2021-12-01")),
                    start_time_fac = d$start_time_fac[1]
                  ),
                  time_num_con = 2000,
                  cad_con = 80) %>%
     mutate( 
       dist.90 = speed_con_corr / 60 * 1.5 * 1000) 

e <- e %>%
     mutate(
        pr =  predict(mod, newdata = e, level = 0:1))
  

e %>%
  filter( pr < .012,
          pr > -.012
          #,start_time_scaled %in% c(0,.2,.4,.6,.9,1)
          ) %>%
  ggplot( aes( x = speed_con_corr, y = hr_con, color = start_time_scaled, group = start_time_scaled)) +
  theme_bw() +
  geom_line(alpha = .7, size = 1.1) +
  geom_point(data = d[d$diff<.1 &
                        d$diff>-.1,], aes(x=speed_con_corr,y=hr_con,
                                          color=start_time_scaled/100),
             alpha=.51,size=.9)


#####

d$pr <-  mod %>% predict(na.action="na.pass") 
d$res <- resid(mod)


pr[,1]

plot( d$speed, d$pr, xlim = c(0,13), type = "p")

plot( d$diff[complete.cases(d[,c(3,9)])], 
      d$pr[complete.cases(d[,c(3,9)])])
abline(0,1,col="red")



#plot( d$speed, pr, type = "l")
#points( d$speed, d$hr, col = "red",pch=19,cex=.1)

qqnorm(mod,abline=c(0,1))
plot( acf( resid( mod)))
plot( acf( resid( mod, type = "normalized")))
plot( pacf( resid( mod, type = "normalized")))


# data_act$residuals <- resid(mod3)
# data_act$pred      <- predict(mod3)
# summary(mod3)
# anova(mod3)
# acf(resid(mod3))
# acf(resid(mod3, type = "normalized"))
# 
# Variogram(mod3,form = ~ cad.chunk + time_num ) %>% plot()
# Variogram(mod3,form = ~ chunkno|start_time) %>% plot(ylim=c(0,1.2))
# 
# plot(mod3)
# plot(mod3, form = resid(.,type="p")~cad.chunk, abline = c(0,0))
# plot(mod3, form = resid(.,type="p")~speed_con_corr, abline = c(-3000,500))
# plot(mod3, form = resid(.,type="p")~time_num, abline = c(0,0))
# plot(mod3, form = resid(.,type="p")~start_time_scaled, abline = c(0,0))
# 

mod %>%
  effects::predictorEffects(.,
                            partial.residuals = TRUE
  ) %>%
  plot()

rcompanion::nagelkerke(mod)
 
# # mod3 %>% 
# #   effects::predictorEffects(., 
# #                             partial.residuals = TRUE,
# #                             pch = "."
# #   ) %>% 
# #   plot()
# 

