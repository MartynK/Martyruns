library(ggplot2)
library(splines)
library(nlme)

#######

source(file = "preproc_v2.r")

params <- expand.grid(
  hr.forward = c(0),
  hr.backward = c(35),
  speed.forward = c(0),
  speed.backward = c(0),#,5,10),
  padding    = c(7),
  hr.stat = c("mean"),#,"max"),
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
  
  if (params$hr.stat[i] == "mean") {
    data$hr.chunk[j]    <-   data$hr[hrrows] %>% mean()  
  }
  
  if( params$speed.stat[i] == "mean") {
    data$speed.chunk[j] <-  data$speed[speedrows] %>% 
                               mean()
  }

}

# cc_fantastic <- ccf(x = data_act$speed[is.na(data$hr) == FALSE],
#     y = residuals(mod4),
#     lag.max = 200,
#     main = "Cros-Correlation Plot",
#     ylab = "CCF",
#     plot = TRUE)
# 
# data$lazyspeed <- lag( data$speed, cc_fantastic$lag[which( cc_fantastic$acf == max(cc_fantastic$acf))] %>% abs())
# cor(data$hr,data$lazyspeed, use = "complete.obs")
# lm(hr~lazyspeed,data) %>% effects::predictorEffects(partial.residuals = TRUE) %>% plot()
# 
# 
# # ccf time series
# cc_fantastic <- ccf(x = data$hr[is.na(data$hr) == FALSE], 
#     y = data$cad[is.na(data$hr) == FALSE], 
#     lag.max = 100,
#     main = "Cros-Correlation Plot",
#     ylab = "CCF")
# 
# data$lazycad <- lag( data$cad, cc_fantastic$lag[which( cc_fantastic$acf == max(cc_fantastic$acf))] %>% abs())
# cor(data$lazycad,data$hr, use = "complete.obs")
# lm(hr~lazycad,data) %>% effects::predictorEffects(partial.residuals = TRUE) %>% plot()
# 
# lm( hr ~ lazyspeed + lazycad, data[data$actual_run==TRUE,]) %>% summary()
# 
# # ccf time series
# ccf(x = data$speed[is.na(data$hr) == FALSE], 
#     y = data$time_num[is.na(data$hr) == FALSE], 
#     lag.max = 400,
#     main = "Cros-Correlation Plot",
#     ylab = "CCF")
#######

params <- expand.grid(
  cad.forward = c(13),
  cad.backward = c(5),
  padding    = 0,
  cad.stat = c("median"),#,"end","begin","min"),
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

if( params$cad.stat[i] == "median") {
    data$cad.chunk[j] <-  data$cad[cadrows] %>% 
      median()
  }

}

##########

##########

data_act <- data %>%
  filter( is.na(hr.chunk) == FALSE,
          actual_run == TRUE)



mod5 <- gls( hr.lead.17 ~ 
               ns( speed, df = 3) * 
               ns( start_time, df = 3) +
               ns( cad, df = 3) +
               ns( time_num, df = 3) #+
             , data = data[seq(1,75000,7),] %>%
               filter(actual_run==TRUE)
             , na.action = "na.omit"
             #, weights = varExp()
             , correlation= corAR1()#form = ~time_num|start_time)
             #, correlation = corGaus(form = ~chunkno|start_time)            
             #, correlation = corARMA(form = ~chunkno|start_time, p=1,q=1)
             #corLin()#corSpher()#corExp()#corGaus()#
             #corRatio()
)

mod3<-mod5