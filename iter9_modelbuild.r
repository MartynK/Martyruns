#library(GGally)
library(splines)
library(nlme)
library(dplyr)
library(lubridate)
library(lme4)

load("d_as_in_data.rdata")

# set.seed(12345)
# f <- e[ sample(1:nrow(e),100000),]

e_bu <- e

e <- e %>%
        filter( is.na( hr) == FALSE,
                hr > 100,
                is.na( dist.90) == FALSE,
                is.na( start_time_scaled) == FALSE,
                is.na( time_rank) == FALSE,
                start_time_fac != unique(e$start_time_fac)[349]
                )


KNOTNO <- 23
knots <- rep( 0, KNOTNO)
for( i in 1:KNOTNO) {
   knots[i] <- i / ( 1 + KNOTNO)
}
knots <- quantile(e$start_time_scaled, probs = knots)

mod_interact <- lmer( hr ~
                     + ns( dist.90, df = 1, Boundary.knots=c(125,240))
                     * ns( start_time_scaled, df = 11)
                     + ns( start_time_scaled, knots = knots)
                     + ns( time_rank, df = 3, Boundary.knots=c(2,115))
                     + (1)
                     + (time_rank || start_time_fac)
                     #+ (speed | start_time_fac)
                     , e
                     , na.action = "na.omit"
                     , control = lmerControl(optimizer='bobyqa')
)

#save(mod_interact, file = "finalmodel.rdata")


e$hr_pred <- predict(mod_interact)
e$hr_pred_pop <- predict(mod_interact, 
                         allow.new.levels = TRUE, 
                         newdata = e %>% mutate(start_time_fac = factor("a")))
e$resid <- resid( mod_interact)
e$resid_pop <- e$hr - e$hr_pred_pop


#######
save.image( "iter9_modelbuild.rdata")

# rmarkdown::render('quickreport_iter9.Rmd', 'html_document')

