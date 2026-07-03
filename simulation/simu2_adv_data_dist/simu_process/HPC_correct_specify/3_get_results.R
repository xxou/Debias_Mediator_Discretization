# ***************************************************
#          HPC: get results                    -----
# ***************************************************
# vim 3_get_results.R
# Rscript 3_get_results.R 


unit_n = 1000
# Job settings
param_grid <- expand.grid(seed = 1:unit_n,
                          n = c(500, 1000, 2000, 5000, 50000),
                          equal = c("freq", "width")
)


param_grid$file_name <- paste0(here::here("simulation/simu2_adv_data_dist/output/hpc_data/simu_correct_specification/est_"),
                               param_grid$seed, 
                               "_n", param_grid$n, 
                               "_", param_grid$equal,
                               ".Rdata") 


simu.results.i <- list()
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
    simu.results.i[[i]] = out
  }} 


simu.results <- simu.results.i |> purrr::map_df(~ .x)
rownames(simu.results) = NULL

save(simu.results, file = here::here("simulation/simu2_adv_data_dist/output/hpc_data/simu_correct_specification/simu.correct.results.Rdata"))
