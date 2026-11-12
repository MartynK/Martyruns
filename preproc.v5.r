library(stringr)
library(dplyr)

read_hrm <- function(fl) {
  
  flp <- str_split(fl,"/")[[1]][8] 
  flp <- str_split(flp,".hrm")[[1]][1]
  
  flp
  

  
  
  dat <- readLines(fl)
  
  # dat %>% as.data.frame %>% View
  
  dat <- dat[(which(dat == "[HRData]")+1):length(dat)] %>% as.data.frame
  colnames(dat) <- "d"
  
  dat <- cbind( dat, stringr::str_split(dat$d,"\t",2, simplify = TRUE) )
  
  dat <- dat %>% 
           mutate(across(2:3,as.numeric)) %>% 
           select(2:3)
  
  colnames(dat) <- c("hr","speed")
  
  data_pr <- dat %>%
    mutate( stride = NA,
            dist = NA,
            cad = NA,
            alt = NA,
            Time = 1:nrow(dat),
            time_num = Time,
            stride = NA,
            hr_lead_18 = lead(hr,18),
            start_time =  paste0(substr(flp,1,2) %>% paste0("20",.), "-",
                                 substr(flp,3,4), "-", substr(flp,5,6)) %>% date,
            dist.90 = NA,
            speed.90 = NA)
  
  data_pr$actual_run <- TRUE
  data_pr$actual_run[1:90] <- FALSE
  #data_pr$actual_run[dat_pr$speed.90<3] <- FALSE
  
  data_pr$dist <- 0
  for (i in 2:nrow(data_pr)) {
    data_pr$dist[i] <- data_pr$dist[i-1] + data_pr$speed[i]
  }
  data_pr$dist <- data_pr$dist / 36
  
  data_pr$dist.90 <- sapply( 1:nrow(data_pr), function(x){
    if (x <= 90) {
      return(0)
    } else {
      return(data_pr$dist[x] - data_pr$dist[x-90])
    }
  })
  data_pr$speed.90 <- data_pr$dist.90 / 90 * 3.6
  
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
  
  #plot(dat$hr,dat$speed,type="l")
  
  # data_pr %>%
  #   ggplot(aes(x = hr_lead_18, y = speed, color = actual_run)) +
  #   theme_bw() +
  #   geom_point(alpha = .1)
  
  return(data_pr)
}
 
filez <- list.files("data_hrm/")

fl <- filez[1]

dat <- read_hrm(fl)

