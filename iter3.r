library(ggplot2)
library(splines)
library(dplyr)
library(nlme)

#######

#source(file = "preproc_v2.r")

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


##########

# # ccf time series

d2 <- data %>%
       filter(actual_run == TRUE,
              is.na(data$speed) == FALSE,
              is.na(data$hr) == FALSE)


cc_fantastic <- ccf(x = d2$speed,
    y = d2$hr,
    lag.max = 20,
    main = "Cros-Correlation Plot",
    ylab = "CCF",
    plot = TRUE)#FALSE)
# 
d2$lazyspeed <- lag( d2$speed, 
                       cc_fantastic$lag[which( cc_fantastic$acf == max(cc_fantastic$acf))] %>% abs()
                     )
#cor(d2$hr,d2$lazyspeed, use = "complete.obs")

d2 <- d2 %>%
        filter(is.na(lazyspeed) == FALSE
               ,lazyspeed > 0
               ,lazyspeed < quantile(d2$lazyspeed, probs=.995, na.rm = TRUE)) %>%
          .[ seq(1,nrow(.),5),]

d3 <- d2 %>%
  filter(start_time == d2$start_time[nrow(d2)])

mod0 <- gls(hr~
              ns(
                 lazyspeed
                 ,df=3)
            ,d3
            #,random = ~1|start_time
            ,na.action = "na.omit"
            ,weights = varExp(form=~fitted(.))
            ,correlation = corARMA(form = ~ time_num,
                                   p = 0, q = 1
                                   ,value = c(.85)#,.9)
                                   )
            #,control = lmeControl(opt = "optim", lower = c(0,0,0), method = "L-BFGS-B" )
            )

acf(resid(mod0), na.action = na.omit) %>% plot
acf(resid(mod0, type = "normalized"), na.action = na.omit) %>% plot
plot(mod0)
summary(mod0)
#rcompanion::nagelkerke(mod0)

effects::predictorEffects(mod0) %>% plot
effects::predictorEffects(mod0, residuals = TRUE) %>% plot

#%>% effects::predictorEffects(partial.residuals = FALSE) %>% plot()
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
  cad.forward = c(10,11,12,13,14,15,16,17,18,19),
  cad.backward = c(2,3,4,5,6,7,8,9,10,12,14),
  padding    = 0,
  cad.stat = c("median"),#,"end","begin","min"),
  cor = NA
)

params <- params %>%
  mutate( padding = 43 - cad.backward -
            cad.forward) %>%
    filter( padding >= 0)

load("params_cad.rdata")

params <- left_join(params %>% select(-cor), params_sav)


#######
# outer loop
pb <- txtProgressBar()
for (i in 1:nrow(params)) {
  
  if ( is.na(params$cor[i]) == FALSE) { next }
  
  #######
  # inner loop
  # The chunk is continous therefore only the indexes are of interest (begin, end, etc.)
  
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

    if( params$cad.stat[i] == "begin") {
      data$cad.chunk[j] <-  data$cad[cadrows[1]]
    } else  if( params$cad.stat[i] == "mean") {
      data$cad.chunk[j] <-  data$cad[cadrows] %>% 
        mean()
    } else  if( params$cad.stat[i] == "min") {
      data$cad.chunk[j] <-  data$cad[cadrows] %>% 
        min()
    } else  if( params$cad.stat[i] == "end") {
      data$cad.chunk[j] <-  data$cad[end.chunk]
    } else  if( params$cad.stat[i] == "median") {
      data$cad.chunk[j] <-  data$cad[cadrows] %>% 
        median()
    }
    
    
  }
  
  setTxtProgressBar( pb, i/nrow(params))
  params$cor[i] <- lm( hr.chunk ~ 
                         ns( speed.chunk, df = 3) *
                         ns( start_time, df = 3) +
                         ns( time_num, df = 3) +
                         ns( cad.chunk, df = 3),
                       data[data$actual_run == TRUE,]) %>% 
    summary() %>% .$adj.r.squared 
  
  
  
  
  ##########
  
}
close(pb)
##########

data_act <- data %>%
  filter( is.na(hr.chunk) == FALSE,
          actual_run == TRUE)

params <- rbind( params_sav, params)
params <- unique(params)
params_sav <- params
save( params_sav, file="params_cad.rdata")


load("params_cad.rdata")

params_sav %>% arrange(desc(cor)) %>% head(10) %>% summary

params_sav %>% 
  ggplot( aes( x = cad.forward, 
               y = cor, 
               group = cad.stat, 
               color = cad.stat #cad.backward #hr.backward
  )) +
  #geom_line() +
  #geom_raster() +
  geom_point()

