

data %>%
  ggplot( aes(x = time_num, y = speed, group = start_time_fac)) +
    geom_line() +
    facet_wrap(facets="start_time_fac") +
    geom_line(aes(y=actual_run %>% as.numeric()),color='red',size=2) +
    scale_y_continuous(limits=c(.1,NA))

data_act %>%
  filter( time_num > 1000,
          time_num < 1500,
          cad.chunk > 75,
          cad.chunk < 85) %>%
  mutate( categ = ceiling(start_time_scaled * 5 )) %>%
  ggplot(aes(x = speed.chunk,y=pred,color=start_time_scaled,group = categ)) +
    geom_line() +
    geom_point()

