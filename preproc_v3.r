library(dplyr)
library(lubridate)
library(readr)

preproc_file <- function(fname) {
  require(lubridate)  
  
  data_pr <- read_csv(fname, skip = 2, col_types = cols())
  
  session_time <- read_csv(fname, 
                           skip = 0, 
                           n_max = 1, 
                           col_types = cols())[1,3:4] 
  
  session_time <-  dmy(session_time[[1]]) %>% 
                         as_datetime() + session_time[[2]]
  
  data_pr <- data_pr %>%
    select( -`Sample rate`,
            -`Power (W)`,
            -`Temperatures (C)`,
            -`X12`,
            -`Pace (min/km)`) %>%
    rename( "hr" = `HR (bpm)`,
            "speed" = `Speed (km/h)`,
            "stride" = `Stride length (m)`,
            "dist" = `Distances (m)`,
            "cad" = `Cadence`,
            "alt" = `Altitude (m)`) %>%
    mutate( time_num = Time %>% as.numeric(),
            stride = speed / cad,
            hr.lead.17 = lead(hr,17),
            cad.lead.10 = lead(cad,10),
            start_time = session_time)
  
  
  lag_cor <- function(x, variab = "hr", variab_a = "speed", dir = lead) {
    data_pr %>%
      select( variab_a, variab) %>%
      mutate( y = dir(data_pr %>% select(all_of(variab)) , x)) %>%
      cor(., use = "complete.obs") %>%
      .[1,3]
  }
  
  #sapply( 0:30, "lag_cor") %>% plot(.,type = 'l')
  #sapply( 0:30, FUN = function(x) {lag_cor(x,"cad","hr.lead.17",lag)}) %>% plot(.,type = 'l') 
  # #cadence: lag of 7 compared to HR.lead, which is lagged 17, so.... 10
  
  
  data_pr$dist.90 <- sapply( 1:nrow(data_pr), function(x){
    if (x <= 90) {
      return(0)
    } else {
      return(data_pr$dist[x] - data_pr$dist[x-90])
    }
  })
  data_pr$speed.90 <- data_pr$dist.90 / 90 * 3.6
  
  #hist(data_pr$speed.90,breaks =300)
  
  data_pr$actual_run <- TRUE
  data_pr$actual_run[1:90] <- FALSE
  #data_pr$actual_run[dat_pr$speed.90<3] <- FALSE
  
  data_pr$actual_run <- sapply(1:nrow(data_pr), function(x){
    if ( data_pr$actual_run[x] == FALSE) {
      return(FALSE)
    } else {
      if ( min(data_pr$speed.90[x:min((x+90),nrow(data_pr))],na.rm=TRUE) < 3.5) {
        return( FALSE)
      } else {
        return(TRUE)
      }
    }
  })
  
  # par(mfcol=c(3,1))
  # plot(data_pr$speed)
  # plot(data_pr$speed.90)
  # plot(data_pr$actual_run, type = 'l')
  # par(mfcol=c(1,1))
  
  return(data_pr)
}

filez <- list.files("data/")


for (i in 1:length(filez)) {
  if (i == 1){
    data <- paste0("data/",filez[i]) %>% 
              preproc_file() 
  } else {
    data <- paste0("data/",filez[i]) %>% 
      preproc_file() %>%
          rbind(data, .)
  }
}

#summary(data$cad[data$actual_run==T])

data <- data %>%
           mutate( start_time_dat = start_time,
                   start_time = start_time %>% as.numeric(),
                   start_time_fac = start_time %>% as.factor(),
                   cad = ifelse( is.na(cad) == TRUE, 70, cad))

# # Dg. plot
# data %>%
#   ggplot( aes(x = time_num, y = speed, group = start_time_fac)) +
#   geom_line() +
#   facet_wrap(facets="start_time_fac") +
#   geom_line(aes(y=actual_run %>% as.numeric()),color='red',size=2) +
#   scale_y_continuous(limits=c(.1,NA))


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
    data$hr.chunk[j]    <-   data$hr[hrrows] %>% mean( na.rm = TRUE)  
  }
  
  if( params$speed.stat[i] == "mean") {
    data$speed.chunk[j] <-  data$speed[speedrows] %>% 
      mean( na.rm = TRUE)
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

data$hr.chunk[ is.nan(data$speed.chunk) == TRUE] <- NA

data_act <- data %>%
  filter( is.na(hr.chunk) == FALSE,
          #actual_run == TRUE
          ) %>%
  mutate(start_time_scaled = datescale(start_time)) %>%
  group_by(start_time) %>%
  mutate( chunkno = min_rank(time_num),
          yr = year(start_time_dat) %>% factor())



save(data, data_act, file="data.rdata")

