# ***************************************************
#          HPC: get results                    -----
# ***************************************************
# For predefined fixed-width discretization
# vim 3_get_results.R
# Rscript 3_get_results.R 


unit_n = 1000
# Job settings
param_grid <- expand.grid(seed = 1:unit_n,
                          n = c(500, 5000, 50000)
)


param_grid$file_name <- paste0(here::here("simulation/simu2_adv_data_dist/output/hpc_data/simu_fixed_width/est_fixed_width_"),
                               param_grid$seed, 
                               "_n", param_grid$n, 
                               ".Rdata") 


fixed_width.simu.results.i <- list()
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
    fixed_width.simu.results.i[[i]] = out
  }} 


fixed_width.simu.results <- fixed_width.simu.results.i |> purrr::map_df(~ .x)
rownames(fixed_width.simu.results) = NULL

save(fixed_width.simu.results, file = here::here("simulation/simu2_adv_data_dist/output/hpc_data/simu_fixed_width/fixed_width.simu.correct.results.Rdata"))
