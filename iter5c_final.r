library(dplyr)
library(ggplot2)
library(splines)
library(nlme)
library(emmeans)

#######

#source(file = "preproc_v3.r")
load("data.rdata")

##########

mod3 <- lme( hr.chunk ~ 
              ns( speed.chunk, df = 10) +
              ns( start_time_scaled, df = 39) +
              ns( I( speed.chunk * start_time_scaled), df = 40) + 
              ns( cad.chunk, df = 5) +
              ns( time_num, df = 5) #+
            , data = data_act[data_act$actual_run==TRUE,]
            , random = ~1|start_time
            , na.action = "na.omit"
            #, weights = varExp()
            #, correlation= corAR1(form = ~chunkno|start_time)
            #, correlation = corGaus(form = ~chunkno|start_time)            
            #, correlation = corARMA(form = ~chunkno|start_time, p=2,q=2)
            #corLin()#corSpher()#corExp()#corGaus()#
            #, correlation = corRatio(form = ~chunkno|start_time)
            #, correlation = corExp(form = ~chunkno|start_time)
)

data_act$residuals <- resid(mod3)
data_act$pred      <- predict(mod3)
summary(mod3)
anova(mod3)
acf(resid(mod3))
acf(resid(mod3, type = "normalized"))

Variogram(mod3,form = ~ cad.chunk + time_num ) %>% plot()
Variogram(mod3,form = ~ chunkno|start_time) %>% plot(ylim=c(0,1.2))

plot(mod3)
plot(mod3, form = resid(.,type="p")~cad.chunk, abline = c(0,0))
plot(mod3, form = resid(.,type="p")~speed.chunk, abline = c(-3000,500))
plot(mod3, form = resid(.,type="p")~time_num, abline = c(0,0))
plot(mod3, form = resid(.,type="p")~start_time_scaled, abline = c(0,0))

car::vif(mod3)
qqnorm(mod3, abline=c(0,1))

ranef(mod3) %>% plot()

mod3 %>% 
  effects::predictorEffects(., 
                            #partial.residuals = TRUE
  ) %>% 
  plot( 
    ylim =c(120,190)
    )

rcompanion::nagelkerke(mod3)

# mod3 %>% 
#   effects::predictorEffects(., 
#                             partial.residuals = TRUE,
#                             pch = "."
#   ) %>% 
#   plot()


preds <- ref_grid(mod3, at = list(cad.chunk = 80,
                                  time_num = 1200,
                                  speed.chunk = seq(5,15,.1),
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
                  select(speed.chunk) 
  speeds <- quantile(speeds$speed.chunk, probs = c(.1,.9))
  preds2 <- rbind(preds2, preds %>%
                    filter( start_time_scaled < unique( preds$start_time_scaled)[i] + retro_span,
                            start_time_scaled >= unique( preds$start_time_scaled)[i] - retro_span,
                            speed.chunk > speeds[1],
                            speed.chunk < speeds[2]))
                    
}

data_act %>%
  ggplot(aes(x = start_time_scaled, fill = yr)) +
  theme_bw() +
  geom_histogram(bins=150)


preds2 %>%
  ggplot( aes(x = speed.chunk, 
              y = prediction, 
              group = start_time_scaled, 
              color = start_time_scaled)) +
  geom_line() +
  geom_point()







