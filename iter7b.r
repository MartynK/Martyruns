library(dplyr)
library(ggplot2)
library(splines)
library(splines2)
library(nlme)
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

d <- data_act[ sample(1:nrow(data_act), size = 4000) %>% sort()
               ,]

# data_act %>%
#   ggplot(aes(x = start_time_scaled, fill = yr)) +
#   theme_bw() +
#   geom_histogram(bins=150)

##########
#https://stackoverflow.com/questions/48315268/how-can-i-make-r-using-more-than-1-core-8-available-on-a-ubuntu-rstudio-server

modf <- function() {
  gls( hr_con_shift ~ ns(speed_con_corr, df = 4) 
       + ns( start_time_scaled, df = 42)
       + ns( speed_con_corr * start_time_scaled, df = 2)
       + ns( time_num_con, df = 4)
       + ns( cad_con, df = 4)
       , d
       #,random = ~1|start_time_fac
       ,na.action = "na.omit"
       ,weights=varExp(form = ~ speed_con_corr)
       ,correlation = corARMA(form = ~1|start_time_fac, #a bit simplistic...
                              p=0,q=1
                              #,value=c(.6)
                              )
       #, control = glsControl(opt = "optim",optimMethod = "L-BFGS-B")
  )
}

mod <- modf()


summary(mod)
car::vif(mod)

plot(mod)

mod %>% predictorEffects() %>% plot

# mod %>% ranef %>% plot

d$pr <- predict(mod, newdata = d, na.action = "na.pass")
plot( d$speed_con_corr, d$pr, xlim = c(5,13), type = "l")

plot( d$hr_con_shift[complete.cases(d[,c(3,9)])], 
      d$pr[complete.cases(d[,c(3,9)])])
abline(0,1,col="red")

d %>%
  filter( actual_run == TRUE) %>%
    ggplot( aes( x = speed_con_corr, y = pr, color = start_time, group = start_time)) +
      theme_bw() +
      geom_line(alpha = .2, size = 1)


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
                            #partial.residuals = TRUE
                            pch = "."
  ) %>%
  plot(
    ylim =c(120,190)
    )

#rcompanion::nagelkerke(mod)
 
# # mod3 %>% 
# #   effects::predictorEffects(., 
# #                             partial.residuals = TRUE,
# #                             pch = "."
# #   ) %>% 
# #   plot()
# 



preds <- ref_grid(mod, at = list(cad_con = 80,
                                  time_num_con = 1200,
                                  speed_con_corr = seq(5,12,.1),
                                  start_time_scaled = c(0,   #2018.01
                                                        24.47, #2019.01.
                                                        50,    #2020.01.
                                                        76,    #2021.01
                                                        100) #2021.12
                                  )) %>%
           summary() %>%
             group_by( start_time_scaled)

preds2 <- preds[0,]
retro_span <- 10
for (i in 1:length( unique( preds$start_time_scaled))) {
  speeds <- data_act %>%
              ungroup() %>%
                filter( start_time_scaled < unique( preds$start_time_scaled)[i] + retro_span,
                        start_time_scaled >= unique( preds$start_time_scaled)[i] - retro_span) %>%
                  select(speed_con_corr)
  speeds <- quantile(speeds$speed_con_corr, probs = c(.01,.99))
  preds2 <- rbind(preds2, preds %>%
                    filter( start_time_scaled < unique( preds$start_time_scaled)[i] + retro_span,
                            start_time_scaled >= unique( preds$start_time_scaled)[i] - retro_span,
                            speed_con_corr > speeds[1],
                            speed_con_corr < speeds[2]))

}


preds2 %>%
  ggplot( aes(x = speed_con_corr,
              y = prediction,
              group = start_time_scaled,
              color = start_time_scaled)) +
  geom_line() +
  geom_point()
# 
# 
# 
# 
# 
# 
