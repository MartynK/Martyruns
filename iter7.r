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

#######

#source(file = "preproc_v3.r")
load("data.rdata")
set.seed(12345)

data <- data %>%
         mutate( speed_fac = speed %>% round %>% as.factor,
                 speed_corr = ifelse( speed>12,12,speed),
                 actual_run = ifelse( speed>=5, actual_run, FALSE))

dat_pract <- data[ sample(1:nrow(data), size = 50000) %>% sort(),]

DF <- 5
ojj <- dat_pract$speed %>%
          .[] +.00001 %>%
         log()
ojj <- ojj %>%
          iSpline(df = DF) %>% 
             as.data.frame() %>%
               setNames( letters[1:DF])

#plot(ojj[,1],type = "l")
# plot(ojj[,1],ojj[,2],type = "l")
# par(mfcol=c(1,3))
# plot(ojj[,1],ojj[,2])
# plot(ojj[,1],ojj[,3])
# plot(ojj[,2],ojj[,3])
# par(mfcol=c(1,1))

dat_pract <- dat_pract %>%
               bind_cols( ojj)

d <- dat_pract

lookup <- dat_pract %>%
            select( c("speed", letters[1:DF])) %>%
               distinct() %>%
                 drop_na() %>%
                  arrange(speed)

data_act %>%
  ggplot(aes(x = start_time_scaled, fill = yr)) +
  theme_bw() +
  geom_histogram(bins=150)

##########

fun <- function( b1 = 0,
                 b2 = 0,
                 b3 = 0,
                 b4 = 0,
                 b5 = 0,
                 a,
                 b,
                 c,
                 d,
                 e) {
  
  ifelse( b1 < 0 |
          b2 < 0 |
          b3 < 0 |
          b4 < 0 |
          b5 < 0 
          ,
          return(-10),
          return(
          b1 * a +
          b2 * b +
          b3 * c +
          b4 * d +
          b5 * e
          )
          )
  
  
}

fun_v <- Vectorize(fun)


strt <-         list( b1 = 100,
                      b2 = 1,
                      b3 = 10,
                      b4 = 20,
                      b5 = 1#,
                      # a = 0,
                      # b = 0,
                      # c = 0,
                      # d = 0,
                      # e = 0
                      )

lwr <- c( 0,  0,  0,     0,  0)
upr <- c( 500,  500,  500, 500, 500)
set.seed(12345)
mod <- nlsLM( hr ~ fun_v( b1, b2, b3, b4, b5,
                                    a = a, b = b, c = c, d = d, e = e) +
                   #ns( start_time, df = 20) +
                   actual_run, 
                      data = d,#!!!!!!
                      start = strt,
                      lower = lwr,
                      upper = upr,
                      trace = TRUE,
                      control = nls.lm.control(
                        maxiter = 500,
                        maxfev = 500
                      ))

lookup$pred <- predict(mod, newdata = lookup)

with(lookup, plot( speed, pred, type = 'l'))



mod <-  gls( hr.lead.17 ~ ns(speed_corr, df = 3) 
               * ns( start_time, df = 42)
               #+ actual_run
               ,d[d$actual_run == TRUE,]
               ,na.action = "na.omit"
               ,weights=varExp(form = ~ speed)
               ,correlation = corARMA(form = ~time_num|start_time,
                                      p=4,q=1)
               #, control = glsControl(opt = "optim",optimMethod = "L-BFGS-B")
)

summary(mod)
plot(mod)

mod %>% predictorEffects() %>% plot

#pr <- predict(mod, newdata = cbind( lookup, data.frame( actual_run = rep( TRUE, nrow(lookup)))))
pr <- predict(mod)
dat_pract$pr <- NA
dat_pract$pr[complete.cases(dat_pract[,c(3,9)]) &
               d$actual_run == TRUE] <- pr
plot( dat_pract$speed, dat_pract$pr, xlim = c(5,13), type = "l")

plot( dat_pract$hr[complete.cases(dat_pract[,c(3,9)])], 
      dat_pract$pr[complete.cases(dat_pract[,c(3,9)])])
abline(0,1,col="red")

dat_pract %>%
  filter( actual_run == TRUE) %>%
    ggplot( aes( x = speed_corr, y = pr, color = start_time, group = start_time)) +
      theme_bw() +
      geom_line(alpha = .2, size = 1)


#plot( dat_pract$speed, pr, type = "l")
#points( dat_pract$speed, dat_pract$hr, col = "red",pch=19,cex=.1)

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
# plot(mod3, form = resid(.,type="p")~speed.chunk, abline = c(-3000,500))
# plot(mod3, form = resid(.,type="p")~time_num, abline = c(0,0))
# plot(mod3, form = resid(.,type="p")~start_time_scaled, abline = c(0,0))
# 
car::vif(mod)
# qqnorm(mod3, abline=c(0,1))
# 
# ranef(mod3) %>% plot()
# 
mod %>%
  effects::predictorEffects(.,
                            #partial.residuals = TRUE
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
# 
# preds <- ref_grid(mod3, at = list(cad.chunk = 80,
#                                   time_num = 1200,
#                                   speed.chunk = seq(5,15,.1),
#                                   start_time_scaled = c(0,   #2018.01
#                                                         24.47, #2019.01.
#                                                         50,    #2020.01.
#                                                         76,    #2021.01
#                                                         100) #2021.12
#                                   )) %>% 
#            summary() %>%
#              group_by( start_time_scaled)
# 
# preds2 <- preds[0,]
# retro_span <- 10
# for (i in 1:length( unique( preds$start_time_scaled))) {
#   speeds <- data_act %>%
#               ungroup() %>%
#                 filter( start_time_scaled < unique( preds$start_time_scaled)[i] + retro_span,
#                         start_time_scaled >= unique( preds$start_time_scaled)[i] - retro_span) %>%
#                   select(speed.chunk) 
#   speeds <- quantile(speeds$speed.chunk, probs = c(.01,.9985))
#   preds2 <- rbind(preds2, preds %>%
#                     filter( start_time_scaled < unique( preds$start_time_scaled)[i] + retro_span,
#                             start_time_scaled >= unique( preds$start_time_scaled)[i] - retro_span,
#                             speed.chunk > speeds[1],
#                             speed.chunk < speeds[2]))
#                     
# }
# 
# 
# preds2 %>%
#   ggplot( aes(x = speed.chunk, 
#               y = prediction, 
#               group = start_time_scaled, 
#               color = start_time_scaled)) +
#   geom_line() +
#   geom_point()
# 
# 
# #nnls::nnls()
# 
# 
# 
# 
