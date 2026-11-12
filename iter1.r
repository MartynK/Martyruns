library(readr)
library(dplyr)
library(lubridate)
library(nlme)
library(splines)
library(ggplot2)

data_rr <- read_csv("~/Onedrive/-/Dinamikus Kiválóság Menedzsment - General/Stats, R/R/Martyruns/data/Marton_Kiss_2021-11-02_14-32-11_RR.CSV")


data_pr <- read_csv("~/Onedrive/-/Dinamikus Kiválóság Menedzsment - General/Stats, R/R/Martyruns/data/Marton_Kiss_2021-11-02_14-32-11.CSV", 
                    skip = 2)
data_pr <- data_pr %>%
             select( -`Sample rate`,
                     -`Power (W)`,
                     -`Temperatures (C)`,
                     -`X12`,
                     -`Pace (min/km)`) %>%
               rename( "hr" = `HR (bpm)`,
                       "speed" = `Speed (km/h)`,
                       "stride" = `Stride length (m)`,
                       "dist" = `Distances (m)`)
#View(data_pr)
  
  
#View(data_rr)


data_rr$from <- sapply( 1:nrow(data_rr), function(x){
  sum(data_rr$duration[1:x])})
data_rr$to   <- data_rr$from + data_rr$duration
data_rr$hr   <- 60000 / data_rr$duration
data_rr$from_coarse <- (data_rr$from / 1000) %>% floor()

data_pr$time_num <- as.numeric(data_pr$Time)

plot(data_rr$to,data_rr$hr, type = 'l')
points(x = data_pr$time_num, y = data_pr$hr)

data_glued <- data_rr %>% left_join(., data_pr, 
                                    by = c("from_coarse" =
                                             "time_num"))


data_glued <- data_glued %>% 
                group_by( from_coarse) %>% 
                  mutate( hr_avg = mean(hr.x) %>% round())

plot( data_glued$hr.x, data_glued$hr.y)
abline(a = 0, b = 1, col = 'red')

plot( data_glued$hr_avg, data_glued$hr.y)
abline(a = 0, b = 1, col = 'red')

data_glued %>%
  .[is.na(data_glued$hr.y)== FALSE, ] %>%
    select(hr.x, hr.y, hr_avg, speed) %>%
      cor()

lag_cor <- function(x, variab = "hr") {
  data_pr %>%
    select( speed, variab) %>%
      mutate( y = lead(data_pr %>% select(all_of(variab)) , x)) %>%
        cor(., use = "complete.obs") %>%
          .[1,3]
}


sapply( 0:30, "lag_cor") %>% plot(.,type = 'l')
sapply( 0:30, FUN = function(x) {lag_cor(x,"Cadence")}) %>% plot(.,type = 'l')  
# cadence: lag of 5 compared to HR, which is lagged 17, so.... 12
data_pr <- data_pr %>% mutate( hr.lead.17 = lead(hr,17),
                               cad.lead.12 = lead(Cadence,17))


data_pr$dist.90 <- sapply( 1:nrow(data_pr), function(x){
                                                          if (x <= 90) {
                                                            return(0)
                                                          } else {
                                                            return(data_pr$dist[x] - data_pr$dist[x-90])
                                                          }
                                                        })
data_pr$speed.90 <- data_pr$dist.90 / 90 * 3.6

hist(data_pr$speed,breaks =300)

data_pr$actual_run <- TRUE
# data_pr$actual_run <- ifelse( data_pr$speed > 2 , 
#                               TRUE, FALSE)
data_pr$actual_run[1:90] <- FALSE
data_pr$actual_run[dat_pr$speed.90<3] <- FALSE

data_pr$actual_run <- sapply(1:nrow(data_pr), function(x){
                                if ( data_pr$actual_run[x] == FALSE) {
                                  return(FALSE)
                                } else {
                                  if ( min(data_pr$speed.90[x:min((x+90),nrow(data_pr))]) < 3.5) {
                                    return( FALSE)
                                  } else {
                                    return(TRUE)
                                  }
                                }
                              })

par(mfcol=c(3,1))
plot(data_pr$speed)
plot(data_pr$speed.90)
plot(data_pr$actual_run)
par(mfcol=c(1,1))

data <- data_pr[data_pr$actual_run == TRUE,]
hist( data$cad.lead.12,breaks=50)
plot(data$time_num,data$cad.lead.12,type="l")
points(data$time_num,
       data$speed*10,
       col="red",
       pch=19)
#data_pr$actual_run <- FALSE
# windo <- 30
# for (i in (windo+1):nrow(data_pr)) {
# }


mod1 <- lm( hr.chunk ~ ns( speed.chunk, df = 3) * 
                          ns( start_time, df = 3) +
                          ns( time_num, df = 3) +
                          ns( cad.chunk, df = 3) #+
                          #ns( speed.90, df = 2) #+
                          #ns( cad, df = 2)
             , data = data[data$actual_run==TRUE,]
             , na.action = "na.omit"
             #, weights = varExp()
             # , correlation = corARMA(
             #   #form=formula(~time_num),
             #   p=2,q=2)
             )

summary(mod1)
acf(residuals(mod1))
#plot( mod1,1)
#plot(mod1)

mod1 %>% 
  effects::predictorEffects(., 
                            #partial.residuals = TRUE
                            ) %>% 
    plot()

car::vif(mod1)

preds <- expand.grid( speed.chunk = c(4,6,8,10,min(max(data$speed),12)),
                      cad.lead.10 = c(80),
                      time_num = 1500,
                      start_time = c(min(data$start_time),max(data$start_time)))
preds$speed.90 <- preds$speed

preds$fit <- predict(mod1, newdata = preds)

preds %>%
  ggplot( aes(x = speed.chunk, 
              y = fit, 
              group = start_time, 
              color = start_time)) +
    geom_line() +
    geom_point()

