library(ggplot2)

source(file = "preproc_v2.r")


# params <- expand.grid(
#   hr.forward = c(0),
#   hr.backward = c(30,32,34,36,38),
#   speed.forward = c(0,2,4),
#   speed.backward = c(0),
#   padding    = c(0,2,4,6,8,10,12,14),
#   hr.stat = c("mean","max","end"),
#   speed.stat = c("mean","end","begin","min"),
#   cor = NA
# )

params <- expand.grid(
  hr.forward = c(0),
  hr.backward = c(35),
  speed.forward = c(0),
  speed.backward = c(0),
  padding    = c(7),
  hr.stat = c("mean"),#"max","end"),
  speed.stat = c("mean"),#"end","begin","min"),
  cor = NA
)

params <- params %>%
            mutate( fac = paste0( hr.stat , speed.stat),
                    chunk_length = 1 + padding + 
                                    ifelse( hr.backward > speed.backward, 
                                            hr.backward , speed.backward) +
                                    ifelse( hr.forward > speed.forward,
                                            hr.forward , speed.forward)) %>%
            filter( chunk_length > 30,
                    chunk_length < 60,
                      hr.forward == 0 |
                      speed.forward == 0)
            

load("params.rdata")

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
    
    if( params$hr.stat[i] == "end") {
      data$hr.chunk[j]    <-   data$hr[end.chunk]      
    } else if (params$hr.stat[i] == "mean") {
      data$hr.chunk[j]    <-   data$hr[hrrows] %>% mean()  
    }else if (params$hr.stat[i] == "max") {
      data$hr.chunk[j]    <-   data$hr[hrrows] %>% max()  
    }
    
    if( params$speed.stat[i] == "begin") {
      data$speed.chunk[j] <-  data$speed[speedrows[1]]
    } else  if( params$speed.stat[i] == "mean") {
      data$speed.chunk[j] <-  data$speed[speedrows] %>% 
                                 mean()
    } else  if( params$speed.stat[i] == "min") {
      data$speed.chunk[j] <-  data$speed[speedrows] %>% 
                                 min()
    } else  if( params$speed.stat[i] == "end") {
      data$speed.chunk[j] <-  data$speed[end.chunk]
    }


  }

  setTxtProgressBar( pb, i/nrow(params))
  params$cor[i] <- lm( hr.chunk ~ 
                         ns( speed.chunk, df = 3) *
                         ns( start_time, df = 3) +
                         ns( time_num, df = 3),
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
save( params_sav, file="params.rdata")

params_rational <- params_sav %>%
                      filter( hr.forward == 0 |
                              speed.forward == 0,
                              hr.backward == 0 |
                              speed.backward == 0
                              #,fac == "meanmean"
                              ,chunk_length < 60
                              )

params_rational %>% arrange(desc(cor)) %>% head(20) %>% summary

params_rational %>% 
  ggplot( aes( x = chunk_length, 
               y = cor, group = fac, color = fac #speed.forward #hr.backward
               )) +
  #geom_line() +
  #geom_raster() +
  geom_point()


