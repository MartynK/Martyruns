library(ggplot2)
library(splines)
library(nlme)
library(emmeans)

#######

#source(file = "preproc_v2.r")
load("data.rdata")

params <- expand.grid(
  hr.forward = c(0),
  hr.backward = c(35),
  speed.forward = c(0),
  speed.backward = c(0),
  padding    = c(7),
  hr.stat = c("mean"),
  speed.stat = c("mean")
) %>%
  mutate( fac = paste0( hr.stat , speed.stat),
          chunk_length = 1 + padding + 
            ifelse( hr.backward > speed.backward, 
                    hr.backward , speed.backward) +
            ifelse( hr.forward > speed.forward,
                    hr.forward , speed.forward))

i <- 1

data <- data %>%
  mutate( speed.chunk = NA,
          hr.chunk = NA)

chunk_length <- params$chunk_length[i]

for (j in seq(1,nrow(data),chunk_length)[-1]) {
  # j = beginning
  end.chunk <- min( j + chunk_length - 1, nrow(data))
  timestamp <- data$time_num[j]
  if( data$time_num[end.chunk] != timestamp + chunk_length - 1) {
    end.chunk <- j + which( data$time_num[j:end.chunk] == 
                              max(data$time_num[j:end.chunk]))[1] - 1
  }
  hrrows <- (j + params$hr.backward[i]):(end.chunk - params$hr.forward[i])
  speedrows <- (j + params$speed.backward[i]):(end.chunk - params$speed.forward[i])
  
  if ( all(hrrows == sort(hrrows)) == FALSE ) {
    next #chunk includes next file, edge case
  } else if ( all(speedrows == sort(speedrows)) == FALSE ) {
    next #chunk includes next file, edge case
  }
  
  
  if (params$hr.stat[i] == "mean") {
    data$hr.chunk[j]    <-   data$hr[hrrows] %>% mean()  
  }
  
  if( params$speed.stat[i] == "mean") {
    data$speed.chunk[j] <-  data$speed[speedrows] %>% 
                               mean()
  }

}


##########

params <- expand.grid(
  cad.forward = c(13),
  cad.backward = c(5),
  padding    = 0,
  cad.stat = c("median"),
  cor = NA
)

params <- params %>%
  mutate( padding = 43 - cad.backward -
            cad.forward)

i <- 1

data <- data %>%
  mutate( cad.chunk = NA)

chunk_length <- 43

for (j in seq(1,nrow(data),chunk_length)[-1]) {
  # j = beginning
  end.chunk <- min( j + chunk_length - 1, nrow(data))
  timestamp <- data$time_num[j]
  if( data$time_num[end.chunk] != timestamp + chunk_length - 1) {
    end.chunk <- j + which( data$time_num[j:end.chunk] == 
                              max(data$time_num[j:end.chunk]))[1] - 1
  }
  cadrows <- (j + params$cad.backward[i]):(end.chunk - params$cad.forward[i])

  if ( all(cadrows == sort(cadrows)) == FALSE ) {
    next #chunk includes next file, edge case
  } 
  
if( params$cad.stat[i] == "median") {
    data$cad.chunk[j] <-  data$cad[cadrows] %>% 
      median()
  }

}

##########

datescale <- function( datez) {
  min_d <- min(datez)
  max_d <- max(datez)
  span  <- max_d - min_d
  
  datez <- (datez - min_d) / span * 100
  return(datez)
}

data_act <- data %>%
  filter( is.na(hr.chunk) == FALSE,
          actual_run == TRUE) %>%
  mutate(start_time_scaled = datescale(start_time)) %>%
  group_by(start_time) %>%
  mutate( chunkno = min_rank(time_num),
          yr = year(start_time_dat) %>% factor())

mod1 <- lm( hr.chunk ~ 
              ns( speed.chunk, df = 9) + 
              ns( start_time, df = 17) +
              ns( cad.chunk, df = 3) +
              ns( time_num, df = 4) #+
            , data = data_act[data_act$actual_run==TRUE,]
            , na.action = "na.omit"
)


# mod2 <- gls( hr.chunk ~ 
#                ns( speed.chunk, df = 2) +
#                ns( start_time_scaled, df = 8) +
#                #ns( cad.chunk, df = 3) +
#                #ns( start_time_scaled, df = 4) *
#                ns( time_num, df = 4) #+
#              , data = data_act[data_act$actual_run==TRUE,]
#              #, random = ~1|start_time
#              , na.action = "na.omit"
#              #, weights = varExp()
#              #, correlation= corAR1(form = ~chunkno|start_time)
#              #, correlation = corGaus(form = ~chunkno|start_time)            
#              , correlation = corARMA(form = ~chunkno|start_time, p=1,q=1)
#              #corLin()#corSpher()#corExp()#corGaus()#
#              #corRatio()
# )


mod3 <- lme( hr.chunk ~ 
              ns( speed.chunk, df = 4) *
              ns( start_time_scaled, df = 45) +
              ns( cad.chunk, df = 3) +
              #ns( speed.90, df = 2) +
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

BIC(mod1,mod2,mod3)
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

mod3 %>% 
  effects::predictorEffects(., 
                            partial.residuals = TRUE,
                            pch = "."
  ) %>% 
  plot()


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

preds2 %>%
  ggplot( aes(x = speed.chunk, 
              y = prediction, 
              group = start_time_scaled, 
              color = start_time_scaled)) +
  geom_line() +
  geom_point()






