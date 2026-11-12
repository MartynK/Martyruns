
load(here::here("nonlin_hreq","training history", "compiled","results.Rdata"))

load(here::here("nonlin_hreq","training history", "compiled","best_guesses.Rdata"))

pb <- txtProgressBar()
for (i in 1:length(results2)) {

  out <- data.frame( dev     = results2[[i]]$training_history[,1],
                     dev_min = results2[[i]]$training_history[1,1],
                     iter = 1:nrow(results2[[i]]$training_history),
                     session = i)

  
  for (j in 2:nrow(out)) {
    if ( out$dev_min[j] > out$dev[j]) {
      out$dev_min[j:nrow(out)] <- out$dev[j]
    }
  }
  
  out$dev_min_perc <- out$dev_min / out$dev[1]
  
  if ( i == 1) {
    out_complete <- out
  } else {
    out_complete <- bind_rows(out_complete, out)
  }
  setTxtProgressBar(pb,i/length(results2))

}
close(pb)

out_downsamp <- out_complete[sample(1:nrow(out_complete),size = 20000),]
  
out_downsamp %>%
  ggplot( aes(x=iter,y=dev_min_perc,group= session)) +
    theme_bw() +
    geom_line() +
    geom_smooth(mapping=aes(group="kitty"))


