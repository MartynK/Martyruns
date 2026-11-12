

# Initialize list to store results
results <- list()

# Read each result file

for (file in list.files(here::here("nonlin_hreq",
                                   "training history"), 
                        full.names = TRUE)) {
  try(silent=TRUE,{
    results[[basename(file)]] <- readRDS(file)
  })
}

load(here::here("nonlin_hreq","training history",
                "compiled","results.Rdata"))

results2 <- c(results, results2) 

unique_list_items <- data.frame( item_no = 1:length(results2),
                                 digests = "")
for (i in 1:nrow(unique_list_items)) {
  
  unique_list_items$digests[i] <- paste0( digest::digest(results2[[i]][1],"md5"),
                                          "-",
                                          digest::digest(results2[[i]][3],"md5"))
  
}
unique_list_items  <- unique_list_items %>% distinct( digests,.keep_all = TRUE)

results2 <- results2[unique_list_items$item_no]

save(results2, file = here::here("nonlin_hreq",
                                 "training history",
                                 "compiled",
                                 "results.Rdata"))

# Define the directory
directory <- here::here("nonlin_hreq","training history")

# Get a list of all items in the directory
items <- list.files(path = directory, full.names = TRUE)

# Check which items are files (not directories)
is_file <- !file.info(items)$isdir

# Remove the files
file.remove(items[is_file])

guessed_pars <- data.frame(
  id = 1:length(results2),
  r = rep(NA, length(results2)),
  r_max = rep(NA, length(results2)),
  f = rep(NA, length(results2)),
  iters = rep(NA, length(results2)),
  start_time_fac = rep(NA, length(results2)),
  coef2 = rep(NA, length(results2)),
  coef3 = rep(NA, length(results2)),
  dev = rep(NA, length(results2)),
  plausible = rep(FALSE, length(results2))
)
for (i in 1:length(results2)) {
  
  guessed_pars[i,2:4] <- results2[[i]]$optimization$solution[1:3]
  guessed_pars[i,5]   <- results2[[i]]$optimization$iterations
  guessed_pars[i,6]   <- as.character(results2[[i]]$start_time_fac)
  guessed_pars[i,7:8] <- results2[[i]]$optimization$solution[5:6]
  guessed_pars[i,9]   <- results2[[i]]$optimization$objective
  
  
  if ( guessed_pars$r[i]<=0.05 &
       guessed_pars$r_max[i]>=0.6) {
    guessed_pars$plausible[i] <- TRUE
  }
  
}

best_guesses <- guessed_pars %>% 
  filter(plausible == TRUE) %>% 
  group_by(start_time_fac) %>%
  arrange(dev) %>%
  slice(1) %>%
  .$id %>%
  guessed_pars[.,]

save( best_guesses, file = here::here("nonlin_hreq",
                                      "training history",
                                      "compiled",
                                      "best_guesses.Rdata"))

