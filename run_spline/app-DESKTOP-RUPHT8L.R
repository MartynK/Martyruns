#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    http://shiny.rstudio.com/
#

library(shiny)
library(splines)
library(dplyr)
library(ggplot2)

load(here::here("d_as_in_data.rdata"))
dat <- e

dat <- dat %>%
  mutate(dist.90t = ifelse( dist.90 > 280, 280, dist.90))

set.seed(1234)
dat_small <- sample(1:nrow(dat), 100000) %>% sort %>% dat[.,]
rm(e)

date_range <- (max(dat_small$start_time_dat) - 
    min(dat_small$start_time_dat))

# Define the tricube weighting function
tricube_mod <- function(x) {
  weight <- (1 - abs(x)^3)^3
  ifelse(weight < 0.1, 0.1, weight)
}
Tricube_mod <- Vectorize(tricube_mod)

scaled_to_humread_time <- function(vec) {
  min(dat_small$start_time_dat) + 
    (max(dat_small$start_time_dat) - 
       min(dat_small$start_time_dat)) * vec/100
}
scaled_to_scaled_time <- function(vec, date_range. = date_range) {
  as.numeric(difftime(vec, min(dat_small$start_time_dat))) / 
    as.numeric(date_range.)
}

# Define UI for application that draws a histogram
ui <- fluidPage(
    # Application title
    titlePanel("Old Faithful Geyser Data"),
    # Sidebar with a slider input for number of bins 
    sidebarLayout(
        sidebarPanel(
            sliderInput("window_date",
                        "Dates:",
                        min = as.Date("2010-01-01","%Y-%m-%d"),
                        max = as.Date("2022-06-01","%Y-%m-%d"),
                        value=as.Date("2016-12-01"),
                        timeFormat="%Y-%m-%d"),
            sliderInput("window_length",
                        "Window length:",
                        min = 1,
                        max = 100,
                        value = 90),
        ),
        # Show a plot of the generated distribution
        mainPanel(
           # textOutput("testtext"),
           # plotOutput("distPlot"),
           # plotOutput("specPlot")
        )
    )
)

# Define server logic required to draw a histogram
server <- function(input, output) {

  knots_n <- 3
  knots_det <- 3
  eq_knots <- seq(0,100,length.out = knots_n+2) %>% .[2:(length(.)-1)] 
  form <- paste( "hr_lead_18 ~ ns( dist.90t, df = 3) * ns( start_time_scaled, knots = c(",
                 paste(eq_knots,collapse=","),
                 "))") %>%
    as.formula
  # mod <- lm(  form
  #             , dat_small
  # )
  # 
  # window_pos <- reactive({
  #   scaled_to_scaled_time(input$window_date)
  # })
  
  # window_len <- reactive({
  #   input$window_length / as.numeric(date_range)
  # })
  
  # mod_machine <- reactive({
  #   det_knots <-  c(max( 0,window_pos()-window_len()/2),
  #                   window_pos(),
  #                   min( 100, window_pos()+window_len()/2))
  #   form_det <- paste( "hr_lead_18 ~ ns( dist.90t, df = 3) * ns( start_time_scaled, knots = c(",
  #                      paste(det_knots,collapse=","),
  #                      "))") %>%
  #                 as.formula
  #   dat_small$wght <- Tricube_mod((dat_small$start_time_scaled - window_pos()) /
  #                                   window_len())
  #   mod_det <- lm(  form_det
  #                   , dat_small 
  #                   , weights = dat_small$wght
  #                   )
  #   return(mod_det)
  # })
  
  # pr_machine <- reactive({
  #   mod_det <- mod_machine()
  #   pr <- expand.grid( dist.90t = c(150,225),
  #                      start_time_scaled = seq(0,100,length.out=1000))
  #   pr$wght <- Tricube_mod((pr$start_time_scaled - window_pos()) /
  #                            window_len())
  #   pr$start_time_scaled_wght <- pr$start_time_scaled * pr$wght
  #   pr$pr_simp <- predict(mod, newdata = pr)
  #   pr$pr_2    <- predict(mod_det, newdata = pr)
  #   pr$date_humread <- scaled_to_humread_time(pr$start_time_scaled)
  #   return(pr)
  # })
  
  # pr_local <- reactive({
  #   mod_det <- mod_machine()
  #   pr <- expand.grid( dist.90t = seq(135,225, length.out = 100),
  #                      start_time_scaled = seq(window_pos()-window_len()/2,
  #                                              window_pos()+window_len()/2,
  #                                              length.out=20))
  #   pr$wght <- Tricube_mod((pr$start_time_scaled - window_pos()) /
  #                            window_len())
  #   pr$pr_simp <- predict(mod, newdata = pr)
  #   pr$pr_2    <- predict(mod_det, newdata = pr)
  #   pr$date_humread <- scaled_to_humread_time(pr$start_time_scaled)
  #   return(pr)
  # })
  
  # output$distPlot <- renderPlot({
  #       pr <- pr_machine()
  #       pr %>%
  #         ggplot( aes( x = date_humread, y = pr_simp)) +
  #         theme_bw() +
  #         geom_point() +
  #         geom_point( mapping = aes( y = pr_2,
  #                                    alpha = wght/30), 
  #                     color = "red") +
  #         #geom_point( mapping = aes( y = pr_mischung), color = "green") +
  #         geom_vline(xintercept = scaled_to_humread_time(window_pos()-window_len()/2)) +
  #         geom_vline(xintercept = scaled_to_humread_time(window_pos()+window_len()/2)) +
  #         scale_y_continuous(limit = c(120,210), breaks = c(120,152,170,180)) +
  #         scale_x_datetime( date_breaks = "year", date_labels = "%Y")
  #   })
  #   
  # output$specPlot <- renderPlot({
  #     pr <- pr_local()
  #     pr %>%
  #       ggplot( aes( x = dist.90t,
  #                    y = pr_2,
  #                    group = date_humread,
  #                    color = date_humread)) +
  #       theme_bw() +
  #       geom_line() +
  #       scale_colour_viridis_c(labels = 
  #                                pretty( pr$date_humread),
  #                              breaks = 
  #                                pretty( pr$date_humread) 
  #                              )
  #     })
  #   
  # output$testtext <- renderText({
  #   print(scaled_to_scaled_time(input$window_date))
  # })
    
    
}

# Run the application 
shinyApp(ui = ui, server = server)
