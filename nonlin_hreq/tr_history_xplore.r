library(manipulate)
library(ggplot2)
library(dplyr)
library(splines)


# loading a sample session data
load("d_as_in_data.rdata")
set.seed(2)
data_all <- e %>%
  mutate(start_time_scaled = as.numeric(difftime(
    start_time_dat,
    min(start_time_dat),
    units = "days"
  )) /
    as.numeric(difftime(max(start_time_dat),
                        min(start_time_dat),
                        units = "days"
    ))) %>%
  filter(actual_run == TRUE) %>%
  select(hr, speed, Time, start_time_fac, start_time_scaled) %>%
  filter(complete.cases(.)) %>%
  mutate(stf = forcats::fct_drop(start_time_fac))

load(here::here("nonlin_hreq","training history", "results.Rdata"))

ACT_CHUNK <- 2

dat_act <- data_all %>% 
  filter(start_time_fac == results2[[ACT_CHUNK]]$start_time_fac)

plot(dat_act$hr)

data_tr <- as.data.frame(results2[[ACT_CHUNK]]$training_history)
colnames(data_tr) <- c("deviance","r","r_max",
                       "fatigue_gain","hr_standing",
                       "shape1","shape2")

mod <- lm( deviance ~ ns(r,df=3) *
             ns(r_max,df=2) +
             (ns(shape1,df=4) +
             ns(shape2,df=4))^3
             , data_tr)

summary(mod)

pr <- expand.grid( r      = seq(0,0.05,length.out=10),
                   r_max  = seq(0.6,1  ,length.out=5),
                   shape1 = seq(60,300,length.out=241),
                   shape2 = seq(60,180,length.out=20))
pr$pr <- predict( mod, newdata = pr)
pr <- pr %>% filter( pr > 0)

#Have to call manipulate() with plot() first... (bug)
manipulate({
  plot(runif(10),runif(10))
},
shape1_ = slider(150, 300, initial = 170, step = 1, label = "shape1")
)

# Call the manipulate function
manipulate({
  # Plot the curve
  pr_act <- pr %>%
    filter(#shape2 == shape2[which.min(abs(shape2 - shape2_))],
           #shape1 == shape1[which.min(abs(shape1 - shape1_))]
           r == r_,
           r_max == r_max_
           )
  
  history_act <- data_tr %>%
    filter( r > r_ - 0.006,
            r < r_ + 0.006)
  
  # Define break points for binning
  breaks <- c(0.6, 0.65, .75,  0.85, 0.95, 1)
  
  # Use the cut function to bin r_max
  history_act$r_max_binned <- cut(history_act$r_max, breaks, include.lowest = TRUE, labels = FALSE)
  
  # Convert numeric bins to the desired format
  labels <- c(0.6, 0.7,0.8,0.9, 1)
  history_act$r_max_binned <- labels[history_act$r_max_binned]
  
  # Remove NA values (values that were omitted because they didn't fall in any bin)
  history_act <- history_act[!is.na(history_act$r_max_binned), ]
  
  history_act <- history_act %>% 
    mutate(r_max = r_max_binned) %>%
    filter(r_max == r_max_)
  
  
  pr_act %>%
    filter(r_max == r_max_,
           r == r_) %>%
    ggplot( aes(x=shape1,y=log(pr),group=shape2,color=shape2)) +
    theme_bw() +
    geom_line(alpha = 0.2) +
    scale_y_continuous(limits = c(max(min(log(pr$pr)),0.1,na.rm=TRUE),
                                  max(log(pr$pr),na.rm=TRUE))) +
    #facet_wrap(facets="r_max") +
    geom_point( data = history_act, mapping = aes( y = log(deviance)))
  #plot(pr_act$r,pr_act$pr)
  
}, 
shape1_ = slider(150, 300, initial = 170, step = 1, label = "shape1"), 
shape2_ = slider(60, 180, initial = 100, step = 1, label = "shape2"),
r_ = slider(0, 0.05, initial = 0.01, step = seq(0,0.05,length.out=10)[2], label = "r"),
r_max_ = slider(0.6, 1, initial = 0.6, step = 0.1, label = "r_max")
)

# Define a helper function for computing a moving average
moving_average <- function(x, n=3) {
  stats::filter(x, rep(1/n,n), sides=2)
}

# Assuming data_spec is your data frame and hr is the column with your data
# Smooth the data
data_spec <- 
  data_all %>% 
  group_by( start_time_fac) %>%
  mutate(hr_smoothed = moving_average(hr, n=5),
         hr_diff = c(0, diff(hr_smoothed, lag = 1))
         )

quantile(data_spec$hr_diff,na.rm=TRUE,probs=c(0.01,0.02,0.025,0.05,0.95,0.975,0.98,0.99))

#plot(data_spec$hr_diff)


