# ***************************************************
#          HPC: get results                    -----
# ***************************************************

param_grid <- expand.grid(taskfile = "Rscript HPC_task.R",
                          K = c(2, 3, 4, 5),
                          y.family = c("gaussian", "binomial")
)


param_grid$file_name <- paste0(here::here("real_data/output/"), 
                               "K", param_grid$K, 
                               "_", param_grid$y.family, 
                               ".Rdata") 


results.i <- list()
for (i in 1:dim(param_grid)[1]) {
  # Use the same task identifiers as in task.R             
  file_name=param_grid$file_name[i]           
  
  # Attempt to load each result file      
  load_status <- tryCatch({        
    load(file_name)        
    TRUE       
  }, error = function(e) {
    FALSE     
  }) 
  
  
  if (load_status) {
    results.i[[i]] = est
  }} 



save(results.i, file = here::here("real_data/output/PointEstimation.i.Rdata"))
