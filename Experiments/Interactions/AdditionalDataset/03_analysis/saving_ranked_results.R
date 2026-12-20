# =============================================================================
# File    : saving_ranked_results.R  (AdditionalDataset)
# Group   : 03 Analysis | Final results tables and figures | Additional dataset (mccase), linear and interactions
# Purpose : Same as Experiments/Interactions/03_analysis/saving_ranked_results.R
#           for the additional data set: ranked tables of all metrics for "all
#           synthetic" data written to one Excel workbook per formula variant,
#           plus the M1 / M2 figures.
# Outputs : Linear/AdditionalDataset/Results/ResultTables/mccase_new__linear_results_full.xlsx,
#           Interactions/AdditionalDataset/Results/ResultTables/mccase_new__interaction_results_full.xlsx
#           and plot_M1/M2_results_*.png
# Usage   : Run interactively AFTER AdditionalDataset/03_analysis/collect_results.R
#           (uses its objects), with Experiments/ as working directory.
# =============================================================================

#Run collect_results.R
getwd() #C:/Users/atuttar/OneDrive - Tartu Ülikool/Töölaud/UT_work/InsuranceDataGeneration/Experiments
linear_path = paste0(getwd(),"/Linear/AdditionalDataset/Results/ResultTables/mccase_new_")
interaction_path = paste0(getwd(),"/Interactions/AdditionalDataset/Results/ResultTables/mccase_new_")

# Writes one data frame per worksheet into a new Excel workbook.
create_wb_results <- function(beta_results,fit_results,variable_results,pair_wise_results,cate_col_results,num_col_results,correlation_results,cramerv_results){
  wb = openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb,sheetName = "Beta")
  openxlsx::writeDataTable(wb,sheet = "Beta",x = beta_results)
  openxlsx::addWorksheet(wb,sheetName = "Fit")
  openxlsx::writeDataTable(wb,sheet = "Fit",x = fit_results)
  openxlsx::addWorksheet(wb,sheetName = "Variable")
  openxlsx::writeDataTable(wb,sheet = "Variable",x = variable_results)
  openxlsx::addWorksheet(wb,sheetName = "Pair_Wise")
  openxlsx::writeDataTable(wb,sheet = "Pair_Wise",x = pair_wise_results)
  openxlsx::addWorksheet(wb,sheet = "Cate_col")
  openxlsx::writeDataTable(wb,sheet = "Cate_col",x = cate_col_results)
  openxlsx::addWorksheet(wb,sheetName = "Num_col")
  openxlsx::writeDataTable(wb,sheet = "Num_col",x = num_col_results)
  openxlsx::addWorksheet(wb,sheetName = "Correlation")
  openxlsx::writeDataTable(wb,sheet = "Correlation",x = correlation_results)
  openxlsx::addWorksheet(wb,sheetName = "CramerV")
  openxlsx::writeDataTable(wb,sheet = "CramerV",x = cramerv_results)
  return(wb)
}


# Linear case study: preview of the ranked tables, then the workbook
#Linear_results
beta_results %>% ungroup() %>% filter(data_prop == "data_prop_0") %>% select(-coef_diff_old) %>% mutate(M1_rank = min_rank(coef_diff_new),M2_rank = min_rank(MSE_increase),label_M1 = paste0(M1_rank,"\n","(",round(coef_diff_new,5),")"),,label_M2 = paste0(M2_rank,"\n","(",round(MSE_increase,5),")")) %>% rename(M1 = coef_diff_new,M2 = MSE_increase)
avg_variable_results %>% ungroup() %>% filter(data_prop == "data_prop_0") %>% select(-avg_missing_terms) %>% mutate(avg_correct_terms_rank = min_rank(-avg_correct_trems),avg_incorrect_terms_rank = min_rank(avg_incorrect_terms),label_correct_terms = paste0(avg_correct_terms_rank,"\n","(",round(avg_correct_trems,5),")"),label_incorrect_terms = paste0(avg_incorrect_terms_rank,"\n","(",round(avg_incorrect_terms,5),")"))
avg_metric_results %>% ungroup() %>% filter(data_prop == "data_prop_0",glm_type == "glm_true") %>% mutate(avg_PoiDev_rank = min_rank(avg_PoiDev),avg_RMSE_rank = min_rank(avg_RMSE),label_PoiDev = paste0(avg_PoiDev_rank,"\n","(",round(avg_PoiDev,5),")"),label_RMSE = paste0(avg_RMSE_rank,"\n","(",round(avg_RMSE,5),")"),)
avg_pair_wise_MAE_MAPE_linear %>% ungroup() %>% group_by(dataset) %>% summarise(avg_MAE = mean(MAE),avg_MAPE = mean(MAPE)) %>% mutate(avg_MAE_rank = min_rank(avg_MAE),avg_MAPE_rank = min_rank(avg_MAPE),label_MAE = paste0(avg_MAE_rank,"\n","(",round(avg_MAE,5),")"),label_MAPE = paste0(avg_MAPE_rank,"\n","(",round(avg_MAPE,5),")"))
avg_correlation_matrix_differences_linear %>% ungroup() %>% group_by(dataset) %>% summarise(avg_MAE = mean(MAE),avg_MAPE = mean(MAPE)) %>% mutate(avg_MAE_rank = min_rank(avg_MAE),avg_MAPE_rank = min_rank(avg_MAPE),label_MAE = paste0(avg_MAE_rank,"\n","(",round(avg_MAE,5),")"),label_MAPE = paste0(avg_MAPE_rank,"\n","(",round(avg_MAPE,5),")"))
avg_cramerv_matrix_differences_linear %>% ungroup() %>% group_by(dataset) %>% summarise(avg_MAE = mean(MAE),avg_MAPE = mean(MAPE)) %>% mutate(avg_MAE_rank = min_rank(avg_MAE),avg_MAPE_rank = min_rank(avg_MAPE),label_MAE = paste0(avg_MAE_rank,"\n","(",round(avg_MAE,5),")"),label_MAPE = paste0(avg_MAPE_rank,"\n","(",round(avg_MAPE,5),")"))
avg_MAE_MAPE_results_linear %>% ungroup() %>% group_by(dataset) %>% summarise(avg_MAE = mean(avg_MAE),avg_MAPE = mean(avg_MAPE)) %>% mutate(avg_MAE_rank = min_rank(avg_MAE),avg_MAPE_rank = min_rank(avg_MAPE),label_MAE = paste0(avg_MAE_rank,"\n","(",round(avg_MAE,5),")"),label_MAPE = paste0(avg_MAPE_rank,"\n","(",round(avg_MAPE,5),")"))
avg_num_col_MAE_MAPE_CHISQ_linear %>% ungroup() %>% group_by(dataset) %>% summarise(avg_MAE = mean(avg_MAE),avg_MAPE = mean(avg_MAPE)) %>% mutate(avg_MAE_rank = min_rank(avg_MAE),avg_MAPE_rank = min_rank(avg_MAPE),label_MAE = paste0(avg_MAE_rank,"\n","(",round(avg_MAE,5),")"),label_MAPE = paste0(avg_MAPE_rank,"\n","(",round(avg_MAPE,5),")"))

wb_linear = create_wb_results(beta_results = beta_results %>% ungroup() %>% filter(data_prop == "data_prop_0") %>% select(-coef_diff_old) %>% mutate(M1_rank = min_rank(coef_diff_new),M2_rank = min_rank(MSE_increase),label_M1 = paste0(M1_rank,"\n","(",round(coef_diff_new,5),")"),,label_M2 = paste0(M2_rank,"\n","(",round(MSE_increase,5),")")) %>% rename(M1 = coef_diff_new,M2 = MSE_increase),
                              variable_results = avg_variable_results %>% ungroup() %>% filter(data_prop == "data_prop_0") %>% select(-avg_missing_terms) %>% mutate(avg_correct_terms_rank = min_rank(-avg_correct_trems),avg_incorrect_terms_rank = min_rank(avg_incorrect_terms),label_correct_terms = paste0(avg_correct_terms_rank,"\n","(",round(avg_correct_trems,5),")"),label_incorrect_terms = paste0(avg_incorrect_terms_rank,"\n","(",round(avg_incorrect_terms,5),")")),
                              fit_results = avg_metric_results %>% ungroup() %>% filter(data_prop == "data_prop_0",glm_type == "glm_true") %>% mutate(avg_PoiDev_rank = min_rank(avg_PoiDev),avg_RMSE_rank = min_rank(avg_RMSE),label_PoiDev = paste0(avg_PoiDev_rank,"\n","(",round(avg_PoiDev,5),")"),label_RMSE = paste0(avg_RMSE_rank,"\n","(",round(avg_RMSE,5),")"),),
                              pair_wise_results = avg_pair_wise_MAE_MAPE_linear %>% ungroup() %>% group_by(dataset) %>% summarise(avg_MAE = mean(MAE),avg_MAPE = mean(MAPE)) %>% mutate(avg_MAE_rank = min_rank(avg_MAE),avg_MAPE_rank = min_rank(avg_MAPE),label_MAE = paste0(avg_MAE_rank,"\n","(",round(avg_MAE,5),")"),label_MAPE = paste0(avg_MAPE_rank,"\n","(",round(avg_MAPE,5),")")),
                              correlation_results = avg_correlation_matrix_differences_linear %>% ungroup() %>% group_by(dataset) %>% summarise(avg_MAE = mean(MAE),avg_MAPE = mean(MAPE)) %>% mutate(avg_MAE_rank = min_rank(avg_MAE),avg_MAPE_rank = min_rank(avg_MAPE),label_MAE = paste0(avg_MAE_rank,"\n","(",round(avg_MAE,5),")"),label_MAPE = paste0(avg_MAPE_rank,"\n","(",round(avg_MAPE,5),")")),
                              cate_col_results = avg_MAE_MAPE_results_linear %>% ungroup() %>% group_by(dataset) %>% summarise(avg_MAE = mean(avg_MAE),avg_MAPE = mean(avg_MAPE)) %>% mutate(avg_MAE_rank = min_rank(avg_MAE),avg_MAPE_rank = min_rank(avg_MAPE),label_MAE = paste0(avg_MAE_rank,"\n","(",round(avg_MAE,5),")"),label_MAPE = paste0(avg_MAPE_rank,"\n","(",round(avg_MAPE,5),")")),
                              num_col_results = avg_num_col_MAE_MAPE_CHISQ_linear %>% ungroup() %>% group_by(dataset) %>% summarise(avg_MAE = mean(avg_MAE),avg_MAPE = mean(avg_MAPE)) %>% mutate(avg_MAE_rank = min_rank(avg_MAE),avg_MAPE_rank = min_rank(avg_MAPE),label_MAE = paste0(avg_MAE_rank,"\n","(",round(avg_MAE,5),")"),label_MAPE = paste0(avg_MAPE_rank,"\n","(",round(avg_MAPE,5),")")),
                              cramerv_results = avg_cramerv_matrix_differences_linear %>% ungroup() %>% group_by(dataset) %>% summarise(avg_MAE = mean(MAE),avg_MAPE = mean(MAPE)) %>% mutate(avg_MAE_rank = min_rank(avg_MAE),avg_MAPE_rank = min_rank(avg_MAPE),label_MAE = paste0(avg_MAE_rank,"\n","(",round(avg_MAE,5),")"),label_MAPE = paste0(avg_MAPE_rank,"\n","(",round(avg_MAPE,5),")"))
)

openxlsx::saveWorkbook(wb_linear,file = paste0(linear_path,"_linear_results_full.xlsx"),overwrite = TRUE)

# Interactions case study: ranked tables and workbook
#Interaction results
beta_results_int %>% ungroup() %>% filter(data_prop == "data_prop_0") %>% select(-coef_diff_old) %>% mutate(M1_rank = min_rank(coef_diff_new),M2_rank = min_rank(MSE_increase),label_M1 = paste0(M1_rank,"\n","(",round(coef_diff_new,5),")"),,label_M2 = paste0(M2_rank,"\n","(",round(MSE_increase,5),")")) %>% rename(M1 = coef_diff_new,M2 = MSE_increase)
avg_variable_results_int %>% ungroup() %>% filter(data_prop == "data_prop_0") %>% select(-avg_missing_terms) %>% mutate(avg_correct_terms_rank = min_rank(-avg_correct_trems),avg_incorrect_terms_rank = min_rank(avg_incorrect_terms),avg_missing_main_effect_rank = min_rank(avg_missing_main_effect),label_correct_terms = paste0(avg_correct_terms_rank,"\n","(",round(avg_correct_trems,5),")"),label_incorrect_terms = paste0(avg_incorrect_terms_rank,"\n","(",round(avg_incorrect_terms,5),")"),label_missing_main_effect = paste0(avg_missing_main_effect_rank,"\n","(",round(avg_missing_main_effect,5),")"))
avg_metric_results_int %>% ungroup() %>% filter(data_prop == "data_prop_0",glm_type == "glm_true") %>% mutate(avg_PoiDev_rank = min_rank(avg_PoiDev),avg_RMSE_rank = min_rank(avg_RMSE),label_PoiDev = paste0(avg_PoiDev_rank,"\n","(",round(avg_PoiDev,5),")"),label_RMSE = paste0(avg_RMSE_rank,"\n","(",round(avg_RMSE,5),")"),)
avg_pair_wise_MAE_MAPE_int %>% ungroup() %>% group_by(dataset) %>% summarise(avg_MAE = mean(MAE),avg_MAPE = mean(MAPE)) %>% mutate(avg_MAE_rank = min_rank(avg_MAE),avg_MAPE_rank = min_rank(avg_MAPE),label_MAE = paste0(avg_MAE_rank,"\n","(",round(avg_MAE,5),")"),label_MAPE = paste0(avg_MAPE_rank,"\n","(",round(avg_MAPE,5),")"))
avg_correlation_matrix_differences_int %>% ungroup() %>% group_by(dataset) %>% summarise(avg_MAE = mean(MAE),avg_MAPE = mean(MAPE)) %>% mutate(avg_MAE_rank = min_rank(avg_MAE),avg_MAPE_rank = min_rank(avg_MAPE),label_MAE = paste0(avg_MAE_rank,"\n","(",round(avg_MAE,5),")"),label_MAPE = paste0(avg_MAPE_rank,"\n","(",round(avg_MAPE,5),")"))
avg_cramerv_matrix_differences_int %>% ungroup() %>% group_by(dataset) %>% summarise(avg_MAE = mean(MAE),avg_MAPE = mean(MAPE)) %>% mutate(avg_MAE_rank = min_rank(avg_MAE),avg_MAPE_rank = min_rank(avg_MAPE),label_MAE = paste0(avg_MAE_rank,"\n","(",round(avg_MAE,5),")"),label_MAPE = paste0(avg_MAPE_rank,"\n","(",round(avg_MAPE,5),")"))
avg_MAE_MAPE_results_interactions %>% ungroup() %>% group_by(dataset) %>% summarise(avg_MAE = mean(avg_MAE),avg_MAPE = mean(avg_MAPE)) %>% mutate(avg_MAE_rank = min_rank(avg_MAE),avg_MAPE_rank = min_rank(avg_MAPE),label_MAE = paste0(avg_MAE_rank,"\n","(",round(avg_MAE,5),")"),label_MAPE = paste0(avg_MAPE_rank,"\n","(",round(avg_MAPE,5),")"))
avg_num_col_MAE_MAPE_CHISQ_int %>% ungroup() %>% group_by(dataset) %>% summarise(avg_MAE = mean(avg_MAE),avg_MAPE = mean(avg_MAPE)) %>% mutate(avg_MAE_rank = min_rank(avg_MAE),avg_MAPE_rank = min_rank(avg_MAPE),label_MAE = paste0(avg_MAE_rank,"\n","(",round(avg_MAE,5),")"),label_MAPE = paste0(avg_MAPE_rank,"\n","(",round(avg_MAPE,5),")"))

wb_int = create_wb_results(
  beta_results =beta_results_int %>% ungroup() %>% filter(data_prop == "data_prop_0") %>% select(-coef_diff_old) %>% mutate(M1_rank = min_rank(coef_diff_new),M2_rank = min_rank(MSE_increase),label_M1 = paste0(M1_rank,"\n","(",round(coef_diff_new,5),")"),,label_M2 = paste0(M2_rank,"\n","(",round(MSE_increase,5),")")) %>% rename(M1 = coef_diff_new,M2 = MSE_increase),
  variable_results =avg_variable_results_int %>% ungroup() %>% filter(data_prop == "data_prop_0") %>% select(-avg_missing_terms) %>% mutate(avg_correct_terms_rank = min_rank(-avg_correct_trems),avg_incorrect_terms_rank = min_rank(avg_incorrect_terms),avg_missing_main_effect_rank = min_rank(avg_missing_main_effect),label_correct_terms = paste0(avg_correct_terms_rank,"\n","(",round(avg_correct_trems,5),")"),label_incorrect_terms = paste0(avg_incorrect_terms_rank,"\n","(",round(avg_incorrect_terms,5),")"),label_missing_main_effect = paste0(avg_missing_main_effect_rank,"\n","(",round(avg_missing_main_effect,5),")")),
  fit_results =avg_metric_results_int %>% ungroup() %>% filter(data_prop == "data_prop_0",glm_type == "glm_true") %>% mutate(avg_PoiDev_rank = min_rank(avg_PoiDev),avg_RMSE_rank = min_rank(avg_RMSE),label_PoiDev = paste0(avg_PoiDev_rank,"\n","(",round(avg_PoiDev,5),")"),label_RMSE = paste0(avg_RMSE_rank,"\n","(",round(avg_RMSE,5),")"),),
  pair_wise_results =avg_pair_wise_MAE_MAPE_int %>% ungroup() %>% group_by(dataset) %>% summarise(avg_MAE = mean(MAE),avg_MAPE = mean(MAPE)) %>% mutate(avg_MAE_rank = min_rank(avg_MAE),avg_MAPE_rank = min_rank(avg_MAPE),label_MAE = paste0(avg_MAE_rank,"\n","(",round(avg_MAE,5),")"),label_MAPE = paste0(avg_MAPE_rank,"\n","(",round(avg_MAPE,5),")")),
  correlation_results =avg_correlation_matrix_differences_int %>% ungroup() %>% group_by(dataset) %>% summarise(avg_MAE = mean(MAE),avg_MAPE = mean(MAPE)) %>% mutate(avg_MAE_rank = min_rank(avg_MAE),avg_MAPE_rank = min_rank(avg_MAPE),label_MAE = paste0(avg_MAE_rank,"\n","(",round(avg_MAE,5),")"),label_MAPE = paste0(avg_MAPE_rank,"\n","(",round(avg_MAPE,5),")")),
  cate_col_results =avg_MAE_MAPE_results_interactions %>% ungroup() %>% group_by(dataset) %>% summarise(avg_MAE = mean(avg_MAE),avg_MAPE = mean(avg_MAPE)) %>% mutate(avg_MAE_rank = min_rank(avg_MAE),avg_MAPE_rank = min_rank(avg_MAPE),label_MAE = paste0(avg_MAE_rank,"\n","(",round(avg_MAE,5),")"),label_MAPE = paste0(avg_MAPE_rank,"\n","(",round(avg_MAPE,5),")")),
  num_col_results =avg_num_col_MAE_MAPE_CHISQ_int %>% ungroup() %>% group_by(dataset) %>% summarise(avg_MAE = mean(avg_MAE),avg_MAPE = mean(avg_MAPE)) %>% mutate(avg_MAE_rank = min_rank(avg_MAE),avg_MAPE_rank = min_rank(avg_MAPE),label_MAE = paste0(avg_MAE_rank,"\n","(",round(avg_MAE,5),")"),label_MAPE = paste0(avg_MAPE_rank,"\n","(",round(avg_MAPE,5),")")),
  cramerv_results = avg_cramerv_matrix_differences_int %>% ungroup() %>% group_by(dataset) %>% summarise(avg_MAE = mean(MAE),avg_MAPE = mean(MAPE)) %>% mutate(avg_MAE_rank = min_rank(avg_MAE),avg_MAPE_rank = min_rank(avg_MAPE),label_MAE = paste0(avg_MAE_rank,"\n","(",round(avg_MAE,5),")"),label_MAPE = paste0(avg_MAPE_rank,"\n","(",round(avg_MAPE,5),")"))
)

openxlsx::saveWorkbook(wb_int,file = paste0(interaction_path,"_interaction_results_full.xlsx"),overwrite = TRUE)

# Figures --------------------------------------------------------------------
# Plot of metric M1 or M2 against the proportion of added synthetic data
# (0, 0.2, ..., 1) per method, with the "all synthetic" value (proportion 0 in
# the code) shown on a secondary, rescaled y-axis to the right of a dashed line.
plot_beta_results_2 = function(beta_results,metric,scailing_factors=c(5,2),reduction_factor = 0.75){
  # browser()
  #Add training data for other data_props
  metric_value_training = beta_results[[metric]][which(beta_results$dataset=="training")]
  beta_results <- beta_results %>% dplyr::add_row(dataset = "training",data_prop = c("data_prop_0.2","data_prop_0.4","data_prop_0.6","data_prop_0.8","data_prop_1"),!!rlang::sym(metric):= metric_value_training)
  beta_results <- beta_results %>% dplyr::add_row(dataset = unique(beta_results[["dataset"]]),data_prop = "data_prop_beginning",!!rlang::sym(metric):= metric_value_training)
  beta_results_no_0 = beta_results %>% filter(data_prop != "data_prop_0")
  beta_results_only_0 = beta_results %>% filter(data_prop == "data_prop_0")
  
  scale_multiplier = pmax(round(max(beta_results_only_0[[metric]], na.rm = TRUE)/max(beta_results_no_0[[metric]], na.rm = TRUE)/scailing_factors[1])*scailing_factors[1]/scailing_factors[2],1)
  
  beta_results$metric_scaled = beta_results[[metric]]/scale_multiplier
  beta_results$metric_scaled[which.max(beta_results$metric_scaled)] = beta_results$metric_scaled[which.max(beta_results$metric_scaled)]*reduction_factor #This is added so the last point is not too high
  beta_results[[metric]][which(beta_results$data_prop == "data_prop_0")] = beta_results$metric_scaled[which(beta_results$data_prop == "data_prop_0")]
  
  p = ggplot(beta_results, aes(
    x = factor(
      data_prop,
      levels = c(
        "data_prop_beginning",
        "data_prop_0.2",
        "data_prop_0.4",
        "data_prop_0.6",
        "data_prop_0.8",
        "data_prop_1",
        "data_prop_0"
      ),labels = 
        c(
          "0",
          "0.2",
          "0.4",
          "0.6",
          "0.8",
          "1",
          "All synthetic"
        )
    ),
    y = !!rlang::sym(metric),
    group = dataset
  )) +
    geom_line(data = beta_results %>% filter(data_prop != "data_prop_0"),aes(color = dataset),linewidth = 1) +
    geom_line(data = beta_results %>% filter(data_prop == "data_prop_0"|data_prop == "data_prop_1"),color = "black",linewidth = 0.75,linetype = "dotted")+
    geom_vline(xintercept = length(unique(beta_results[["data_prop"]]))-0.75,color = "black", linetype = "dashed",linewidth = 0.5)+
    geom_point(data = beta_results %>% filter(data_prop == "data_prop_0"),aes(color = dataset),size = 5) +
    theme_minimal()+
    ggtitle(paste0("Plot of metric: ", metric))+
    scale_color_manual(values = c("#FF5733","#33BA57","#5733FF","#FF3371","#33FFD3","#FFD700","#8B3513","#201590","#10CF7F","#1E90FF","#3E908F"))+
    xlab("Additional synthetic data proportion")+
    labs(color = "Method")+
    coord_cartesian(ylim = c(0, round(max(beta_results_no_0[[metric]], na.rm = TRUE) * 1.1)/25)*25)+
    scale_y_continuous(name = paste0("Value of ",metric), 
                       breaks = seq(0, max(beta_results_no_0[[metric]], na.rm = TRUE), by = 25),sec.axis = sec_axis(~.*scale_multiplier,name = paste("Asymptotic value of ",metric))) +
    guides(color = guide_legend(ncol = 2))+
    theme(legend.position = "inside",legend.position.inside = c(0.2,0.75),legend.background = element_rect(fill = "white",color ="black"),legend.key.size = unit(0.15,"cm"),legend.key.height = unit(0.15,"cm"),legend.text = element_text(size = 5),panel.grid = element_line(color = "gray",size = 0.5,linetype = 2))
  
  
  # p2 = ggplot(beta_results_only_0, aes(
  #   x = factor(
  #     data_prop,
  #     levels = c(
  #       "data_prop_0"
  #     ),labels = 
  #       c(
  #         "All synthetic data"
  #       )
  #   ),
  #   y = !!rlang::sym(metric),
  #   group = dataset
  # )) +
  #   geom_point(aes(color = dataset),linewidth = 1) +
  #   theme_minimal()+
  #   scale_color_manual(values = c("#FF5733","#33BA57","#5733FF","#FF3371","#33FFD3","#FFD700","#8B3513","#201590","#10CF7F","#1E90FF"))+
  #   xlab("Synthetic data proportion")+
  #   ylab(paste0("Asymptotic value of ",metric))+
  #   labs(color = "Method")+
  #   scale_y_continuous(limits = c(0, max(beta_results_only_0[[metric]], na.rm = TRUE) * 1.1), 
  #                      breaks = seq(0, max(beta_results_only_0[[metric]], na.rm = TRUE), by = 25)) +
  #   theme(legend.position = "none",legend.position.inside = c(0.2,0.75),legend.background = element_rect(fill = "white",color ="black"),legend.key.size = unit(0.25,"cm"),legend.key.height = unit(0.25,"cm"),legend.text = element_text(size = 8))
  # 
  # 
  # 
  # ggpubr::ggarrange(p,p2)
  return(p)
}

# Paper notation: M1 = coef_diff_new, M2 = MSE_increase; paper method labels
beta_results_2 = beta_results
beta_results_2$M1 = beta_results_2$coef_diff_new
beta_results_2$M2 = beta_results_2$MSE_increase

# beta_results_2$dataset = dplyr::case_when(
#   beta_results_2$dataset == "MICE" ~ "MICE_PART_SYN",
#   beta_results_2$dataset == "MICE_ALL_SYNTHETIC" ~ "MICE_FULL_SYN",
#   TRUE ~ beta_results_2$dataset
# )

# Save the M1 / M2 figures of the linear case study (two scalings of the secondary axis)
plot_beta_results_2(beta_results_2,"M1",scailing_factors = c(12,3),reduction_factor = 1) %>% ggsave(filename = paste0(linear_path,"plot_M1_results_12_3_scale.png"),plot = .,device = "png",width=20,height = 10,dpi = 300,units = "cm")
plot_beta_results_2(beta_results_2,"M1",scailing_factors = c(12,6),reduction_factor = 1) %>% ggsave(filename = paste0(linear_path,"plot_M1_results_12_6_scale.png"),plot = .,device = "png",width=20,height = 10,dpi = 300,units = "cm")

plot_beta_results_2(beta_results_2,"M2",scailing_factors = c(12,3),reduction_factor = 1) %>% ggsave(filename = paste0(linear_path,"plot_M2_results_12_3_scale.png"),plot = .,device = "png",width=20,height = 10,dpi = 300,units = "cm")
plot_beta_results_2(beta_results_2,"M2",scailing_factors = c(12,6),reduction_factor = 1) %>% ggsave(filename = paste0(linear_path,"plot_M2_results_12_6_scale.png"),plot = .,device = "png",width=20,height = 10,dpi = 300,units = "cm")
