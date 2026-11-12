library(GGally)
library(splines)
library(nlme)
library(dplyr)
library(lubridate)
library(lme4)

load(here::here("iter9_modelbuild.rdata"))

anova(mod_interact)
BIC(mod_interact) # 6830902 # 6790494
car::vif( mod_interact)

cor(e$hr,e$hr_pred)
cor(e$hr,e$hr_pred_pop)
cor(e$hr_pred_pop,e$hr_pred)

assign_dens <- function( sp, tim, dens.) {
  
  dens.$z[
    which(dens$x >= sp )[1],
    which(dens$y >= tim )[1]
  ]
  
}



# random effect correlations
fig_1 <- mod_interact %>% ranef %>% plot 

ranef_df <- mod_interact %>% 
              ranef %>% 
              as.data.frame()

# Intercept through time
fig_2 <-
  ranef_df %>%
    filter( term == "(Intercept)") %>%
    ggplot( aes( x = as.character(grp),
                 y = condval, 
                 group = term)) +
        theme_bw() +
        geom_point() +
    geom_smooth(se = FALSE) 


# slope through time
fig_3 <- 
  ranef_df %>%
    filter( term != "(Intercept)") %>%
    ggplot( aes( x = as.character(grp),
                 y = condval, 
                 group = term)) +
      theme_bw() +
      geom_point() +
      geom_smooth(se = FALSE)
  

jpeg( "fig_4.jpg", width = 1800, height = 1350)
par(mfcol=c(2,2))
acf(residuals(mod_interact))
acf(resid(mod_interact,arg="partial"))
pacf(residuals(mod_interact))
pacf(resid(mod_interact,arg="partial"))
par(mfcol=c(1,1))
dev.off()

pr <- expand.grid( #sp_ave = seq( 2,13,.01),
  speed  = seq( 4,12,.1),
  start_time_scaled = seq(0,100,by = 1),
  start_time_fac = factor("a"),
  time_rank = 50
) %>%
  mutate( year = (start_time_scaled/100*12+2010)%>%round %>%as.factor
          , dist.90 = speed * 1000 / 40
  )

pr$pr_interaction0 <- predict(mod_interact, newdata = pr, allow.new.levels = TRUE)

pr$date_norm <- min(e$start_time_dat) + 
  difftime(max(e$start_time_dat), min(e$start_time_dat)) * pr$start_time_scaled * .01


dens <- MASS::kde2d(e$speed,e$start_time_scaled, n = 100, 
                    h =c(2,1)) 


jpeg( "fig_5.jpg", width = 1800, height = 1350)
image(dens)
dev.off()

# trying to pick a cool cutoff for the next plot
fig_6 <- 
  dens %>%
    # its 3 lists of 100x100 matrices so being a little creative
    .$z %>%
    c() %>%
    as.data.frame() %>%
    ggplot( aes( x = .)) +
    theme_bw() +
    geom_histogram() +
    geom_vline( xintercept = .01, color = "salmon4")


pr$dens <- 0
tr.volume. <-  colSums(dens$x * dens$z)
pr$tr.volume <- 0
for (i in 1:nrow(pr)) {
  pr$dens[i] <- assign_dens(pr$speed[i], pr$start_time_scaled[i], dens) * 100
  pr$tr.volume[i] <- tr.volume.[pr$start_time_scaled[i]+1] 
}
#pr$dens[pr$dens < .01] <- 0

# Density (diferently)
fig_7 <- 
  pr %>% 
    ggplot( aes( x = date_norm, 
                 y = speed, 
                 color = dens)) + 
      geom_point()

# "simple" predictions
fig_8 <- 
  pr %>%
    # dates hand picked by density (one per year)
    filter( start_time_scaled %in% c(2,9,19,24,45,50,61,65,77,84,92,99)) %>%
    # was too much, removed every  second one
    filter( start_time_scaled %in% c(2,19,45,61,77,92,99)) %>%
    ggplot(aes(x = speed, y = pr_interaction0, group = year, color = year)) +
    theme_bw() +
    geom_line( size = 1.5) +
    scale_x_continuous(limits=c(4,13)) +
    scale_y_continuous(limits=c(140,190))

# Dynamic predictions
fig_9 <- 
  pr %>%
    filter( dens > .1) %>%
    ggplot(aes(x = date_norm, y = pr_interaction0, group = speed, 
                color = speed, fill = speed, alpha = dens)) +
    theme_bw() +
    geom_point( shape=19) +
    geom_point( data = pr, alpha = .1, size = .3) +
    geom_line( data = pr %>% filter(speed==6), 
               color = "blue",
               size = 1,
               alpha = 1) +
    geom_line( data = pr %>% filter(speed==9), 
               color = "red",
               size = 1,
               alpha = 1) +
    scale_y_continuous(limits=c(100,200)) +
    scale_x_datetime( breaks = "1 year", 
                      minor_breaks = "6 months",
                      date_labels = "%Y") +
    geom_point( mapping = aes( y = hr, x = start_time_dat),
                data = e[sample( 1:nrow(e), 50000),],
                size = .8, color = "green", 
                alpha = .01)
  

# with(pr%>% filter(speed==12),plot(pr_interaction0,lead(tr.volume,n=2)))
# with(pr%>% filter(speed==12),cor.test(pr_interaction0,lead(tr.volume,n=2)))
# 
# with(pr%>% filter(speed==4),plot(pr_interaction0,lead(tr.volume,n=1)))
# with(pr%>% filter(speed==4),cor.test(pr_interaction0,lead(tr.volume,n=1)))


facno <- unique( e$start_time_fac)[300]

# Example @ exercize no. 300
fig_10 <- 
  e %>%
    filter( start_time_fac == facno) %>%
    ggplot( aes( x = Time, y = hr)) +
      theme_bw() +
      geom_line(mapping = aes( color = speed), size = 1.3) +
      geom_line( mapping = aes( y = hr_pred)
                 , color = "salmon"
                 , size = 1.2
                 ) +
    geom_line( mapping = aes( y = hr_pred_pop)
               , color = "pink"
               , size = 1.1)



fig_11 <- 
  e[sample(1:nrow(e),size=20000),] %>%
    ggplot( aes( x = hr, y = hr_pred_pop)) +
      theme_bw() +
      geom_point(size = 1, alpha = .05) +
      scale_x_continuous(limits = c(100,215)) +
      scale_y_continuous(limits = c(100,215)) +
      geom_abline(intercept = 0, slope = 1, color = "salmon4") +
      geom_point(mapping= aes(y = hr_pred), 
                 size = 1, alpha = .05, color = "red")

fig_12 <- 
e[sample(1:nrow(e),size=20000),] %>%
  ggplot( aes( x = speed, y = resid_pop)) +
  theme_bw() +
  geom_point(size = 1, alpha = .005) +
  #scale_x_continuous(limits = c(100,215)) +
  #scale_y_continuous(limits = c(100,215)) +
  geom_abline(intercept = 0, slope = 0, color = "salmon4") +
  geom_smooth(color = "lightblue") +
  geom_point(mapping= aes(y = resid), 
             size = 1, alpha = .005, color = "red")

fig_13 <-   
e[sample(1:nrow(e),size=20000),] %>%
  ggplot(aes( x = resid, y = resid_pop)) +
  theme_bw() +
  geom_point()

fig_14 <- 
e[sample(1:nrow(e),size=20000),] %>%
  ggplot( aes( x = start_time_scaled, 
               y = resid_pop,
               color = hr,
               fill = hr)) +
  theme_bw() +
  geom_point( alpha = .01, size = .73) +
  geom_smooth(size = .5) +
  scale_y_continuous( limits = c(-65,65))





save.image("iter9_figenerate.rdata")
