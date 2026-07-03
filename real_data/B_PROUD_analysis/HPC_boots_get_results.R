# ***************************************************
#          HPC: get results                    -----
# ***************************************************
# vim 3_get_boots_results.R
# Rscript 3_get_boots_results.R 

unit_n = 1000
# Job settings
param_grid <- expand.grid(taskfile = "Rscript HPC_boots_task.R",
                          boots = 1:1000,
                          K = c(2, 3, 4, 5),
                          y.family = c("gaussian")
)

param_grid$file_name <- paste0(here::here("real_data/output/"), 
                               "boots", param_grid$boots, 
                               "_K",    param_grid$K, 
                               "_",     param_grid$y.family, 
                               ".Rdata") 

boots.results.i <- list()

for (i in 1:dim(param_grid)[1]) {
  # Use the same task identifiers as in task.R             
  file_name = param_grid$file_name[i]           
  
  # Attempt to load each result file      
  load_status <- tryCatch({        
    load(file_name)        
    TRUE       
  }, error = function(e) {
    FALSE     
  }) 
  
  
if (load_status) {
    boots.results.i[[i]] = est
  }
  
} 



boots.results <- boots.results.i |> purrr::map_df(~ .x)
rownames(boots.results) = NULL

save(boots.results, file = here::here("real_data/output/boots.results.Rdata"))
