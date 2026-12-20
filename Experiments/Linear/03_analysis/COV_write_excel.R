# =============================================================================
# File    : COV_write_excel.R
# Group   : 03 Analysis | Results tables | Linear and interactions case studies
# Purpose : Writes the averaged covariance matrices (from
#           cov_matrix_calculation_linear.R / ..._interaction.R) to Excel, one
#           worksheet per method.
# Inputs  : Linear/Results/avg_cov_matricies_linaer.RDS,
#           Interactions/Results/avg_cov_matricies_interaction.RDS
# Outputs : the same paths with extension .xlsx
# Usage   : Run interactively with Experiments/ as working directory.
# =============================================================================

avg_cov_matricies_lin <- readRDS("Linear/Results/avg_cov_matricies_linaer.RDS")
avg_cov_matricies_int<- readRDS("Interactions/Results/avg_cov_matricies_interaction.RDS")
# Writes each matrix of `list_of_avg_cov_matricies` to its own worksheet.

write_cov_mtx_excel <- function(list_of_avg_cov_matricies,path_to_save){
  wb = openxlsx::createWorkbook()
  for(data_name in names(list_of_avg_cov_matricies)){
    openxlsx::addWorksheet(wb,sheetName = data_name)
    openxlsx::writeDataTable(wb,sheet = data_name,x = as.data.frame(list_of_avg_cov_matricies[[data_name]]))
  }
  openxlsx::saveWorkbook(wb,file = path_to_save,overwrite = TRUE)
}

write_cov_mtx_excel(avg_cov_matricies_lin,"Linear/Results/avg_cov_matricies_linaer.xlsx")
write_cov_mtx_excel(avg_cov_matricies_int,"Interactions/Results/avg_cov_matricies_interaction.xlsx")
