#'
#' @title Model-based clustering of one study together with simulated data of the other studies
#' @description Second step of \code{ds.varSelLcm} with several studies: clusters the study's data again with \code{VarSelCluster} from the VarSelLCM package, after adding data simulated from the cluster summaries of the other studies.
#' @details With several studies, \code{ds.varSelLcm} runs four steps: \code{varSelLcmDS1} clusters each study on its own and returns a summary per cluster; \code{varSelLcmDS2} clusters each study again, together with data simulated from the other studies' summaries, so that the studies find comparable clusters; \code{varSelLcmDS3} returns the summary of these final clusters; and \code{varSelLcmDS4} renumbers the clusters to the numbering the client-side function matched across the studies. The summary that belongs to the study itself is recognised by its means and left out. For every cluster of every other study, numeric variables are drawn from a normal distribution with the cluster's mean and standard deviation, truncated at two standard deviations around the mean and at zero, and factors are filled with the cluster's level counts in random order. This is repeated \code{num.iterations} times; all simulated rows are added to the study's own data before the clustering. The result is assigned to the server-side as \code{cluster_pre} by \code{ds.varSelLcm}; nothing is returned to the client.
#' @param df a character string with the name of the data frame. Continuous variables must be numeric, count variables integer and categorical variables factors. The levels of the factors must be numbers (e.g. 0 and 1).
#' @param num.clust the number of clusters
#' @param vbleSelec logical: whether variables are selected, i.e. whether the model may treat some variables as irrelevant for the clustering
#' @param crit.varsel the information criterion for the model selection: 'AIC', 'BIC' or 'MICL' with variable selection, 'AIC', 'BIC' or 'ICL' without
#' @param initModel the number of initialisations of the algorithm that maximises the MICL criterion (only used with \code{crit.varsel = 'MICL'})
#' @param nbcores the number of cores the algorithm uses
#' @param nbSmall the number of small EM algorithms run for the maximum likelihood inference
#' @param iterSmall the number of iterations of each small EM algorithm
#' @param nbKeep the number of chains kept for the final EM algorithm
#' @param iterKeep the maximum number of iterations of each EM algorithm
#' @param tolKeep the difference between two successive iterations of the EM algorithm below which it stops
#' @param num.iterations how many times the data of the other studies are simulated and added to the study's own data before the final clustering
#' @param initialRun_char_vect the cluster summaries of all studies from \code{varSelLcmDS1}, as one comma-separated character string (study by study, column by column)
#' @param colnames_char_vect the column names of those cluster summaries, as one comma-separated character string
#' @param entries_per_study the number of variables times the number of clusters; currently not used
#' @return a list of two: the cluster numbers of the study's own observations, and the fitted model.
#' @author Florian Schwarz for the German Institute of Human Nutrition
#' @import VarSelLCM
#' @import dplyr
#' @import truncnorm
#' @importFrom stringr regex
#' @importFrom tidyr pivot_wider
#' @importFrom tidyr pivot_longer
#' @export
#'

varSelLcmDS2 <- function(df, num.clust, vbleSelec, crit.varsel, initModel, nbcores, nbSmall, iterSmall, nbKeep, iterKeep, tolKeep, num.iterations, initialRun_char_vect, colnames_char_vect, entries_per_study){
  
  df <- internal_loadServersideObject(df, permitted.classes = c("data.frame"))
  
  
  pre_information_vector <- as.numeric(unlist(strsplit(initialRun_char_vect, split = ",")))
  pre_information_colnames <- unlist(strsplit(colnames_char_vect, split = ","))
  
  
  analysed_studies <- length(pre_information_vector) / (length(pre_information_colnames) * num.clust)
  df_cells <- length(pre_information_colnames) * num.clust
  
  #### Analyse which of the summary tables is equal to the study sites df, in order for it to be excluded
  other_study_data <- list()
  for (a in seq_along(1:analysed_studies)){
    
    information_study <- as.data.frame(matrix(data = pre_information_vector[(1 + (a - 1)* df_cells):(df_cells* a)], nrow = num.clust))
    colnames(information_study) <- pre_information_colnames
    
    
    variables_of_interest <- colnames(information_study)[which(!(grepl("results_|Observations", colnames(information_study))))]
    variable_columns <- strsplit(x = variables_of_interest, split =  "_X_", fixed = TRUE)
    
    
    type <- c()
    variables <- c()
    expression <- c()
    for (i in 1:length(variable_columns)){
      
      type[i] <- variable_columns[[i]][1]
      variables[i] <- variable_columns[[i]][2]
      expression[i] <- variable_columns[[i]][3]
      
    }
    
    variable_overview <- data.frame(type, variables, expression)
    
    not_categ <- variable_overview %>%
      filter(!type == "CAT")
    
    categ <- variable_overview %>%
      filter(type == "CAT")
    
    variable_cont <- unique(not_categ$variables)
    variable_cat <- unique(categ$variables)
    
    
    Test_Obj_Drop_Add1 <- information_study %>%
      select(starts_with("Mean_X_")) %>%
      rename_with(~ stringr::str_replace(., regex("^Mean_X_", ignore_case = TRUE), ""))%>%
      mutate(across(everything(), ~.x * information_study$Observations)) %>%
      summarise(across(everything(), sum)) %>%
      mutate(across(everything(), ~.x / sum(information_study$Observations)))
    
    Test_Obj_Drop_Add2 <- information_study %>%
      select(starts_with("CAT_X_")) %>%
      rename_with(~ stringr::str_replace(., regex("^CAT_X_", ignore_case = TRUE), ""))%>%
      summarise(across(everything(), sum)) %>%
      mutate(sweep(across(everything()), 2, as.numeric(t(categ$expression)), "*")) %>%
      select(starts_with(variable_cat)) %>%
      pivot_longer(cols = everything()) %>%
      mutate(name = sub("_X_.*", "", .data$name)) %>%
      group_by(.data$name) %>%
      summarise(value = sum(.data$value, na.rm = FALSE)) %>%
      pivot_wider() %>%
      mutate(across(everything(), ~.x / sum(information_study$Observations)))
    
    Test_Obj_Drop_Add_Complete <- data.frame(Test_Obj_Drop_Add1, 
                                             Test_Obj_Drop_Add2)
    
    
    variable_all <- c(variable_cat,
                      variable_cont)
    
    variables_in_df <- colnames(df)
    
    for (i in 1:length(variable_all)){
      if(!(variable_all[i] %in% colnames(df))){
        
        dummy <- as.numeric(c(rep(NA, dim(df)[1])))
        df$dummy <- dummy
        names(df)[names(df) == "dummy"] <- variable_all[i]
        
      }
    }
    
    
    Test_Obj_Drop_Original <- df %>%
      mutate(across(where(is.factor), as.character)) %>%
      mutate(across(where(is.character), as.numeric)) %>%
      summarise(across(everything(), ~mean(.x, na.rm = TRUE)))
    
    
    Test_Obj_Drop_Original <- Test_Obj_Drop_Original[, order(colnames(Test_Obj_Drop_Original))]
    Test_Obj_Drop_Add_Complete <- Test_Obj_Drop_Add_Complete[, order(colnames(Test_Obj_Drop_Add_Complete))]
    
    
    current_information_equal <- all.equal(Test_Obj_Drop_Add_Complete, 
                                           Test_Obj_Drop_Original)
    
    
    if(identical(current_information_equal, TRUE)){
      
      message("Duplicate Dataset Identified.")
      
    } else {
      
      other_study_data[[length(other_study_data) + 1]] <- information_study
      
    }
    
  }
  
  
  

  
  
  assignments <- list()
  summaries <- list()
  store_dfs <- list()
  
  check_df_total <- list()
  
  for (ww in 1:num.iterations){
    
    
    extension_dfs <- list()
    for (qqq in seq_along(other_study_data)){
      
      data_structure <- other_study_data[[qqq]]
      
      zzz <- list()
      data_extension <- df[1:sum(data_structure$Observations),]
      data_extension[,] <-  NA
      
      
      for (p in 1:length(variable_cont)){
        
        for (j in 1:dim(data_structure)[1]) {
          
          
          mean <- data_structure[[paste0("Mean_X_",variable_cont[p])]][j]
          sd <- data_structure[[paste0("SD_X_",variable_cont[p])]][j]
          length_1 <- data_structure$Observations[j]
          
          if(!(all(is.na(data_structure[[paste0("Mean_X_",variable_cont[p])]])))){
            
            
            if(mean - 2*sd < 0){
              var_min <- 0
            } else {
              var_min <- mean - 2*sd
            }
            
            var_max <- mean + 2*sd
            
            zzz[[j]] <- rtruncnorm(length_1, mean = mean, sd = sd, a = var_min, b = var_max)
            
          } 
          
        }
        
        tmp_collect <- unlist(zzz)
        
        if(!(all(is.na(data_structure[[paste0("Mean_X_",variable_cont[p])]])))){
          data_extension[[variable_cont[p]]] <- tmp_collect
        }
      }
      
      
      
      for (p in 1:length(variable_cat)){
        
        current_cat_variable <- data_structure[which(grepl(paste0("_X_" , variable_cat[p], "_X_"), colnames(data_structure), fixed = TRUE))]
        
        if(!(all(is.na(current_cat_variable)))){
          
          
          
          uuu <- list()
          
          for (j in 1:dim(data_structure)[1]){
            
            lll <- list()
            
            for (k in 1:dim(current_cat_variable)[2]){
              
              lll[[k]] <- rep(as.numeric(strsplit(colnames(current_cat_variable[k]), "_X_")[[1]][3]), current_cat_variable[j,k])
              
            } 
            
            tmp_cat <- sample(unlist(lll))
            uuu[[j]] <- tmp_cat
            
          }
        }
        
        
        if(!(all(is.na(current_cat_variable)))){
          
          tmp_coll <- unlist(uuu)
          data_extension[[variable_cat[p]]] <- as.factor(tmp_coll)
          
        }
        
        if((all(is.na(current_cat_variable)))){
          
          data_extension[[variable_cat[p]]] <- as.factor(c(rep(NA, sum(data_structure$Observations))))
          
        }
        
        
        
      }
      
      for (u in 1:length(colnames(df))){
        
        if(inherits(df[[u]], "integer")){
          
          data_extension[[u]] <- as.integer(round(data_extension[[u]]))
          
        }
        
      }
      
      
      
      extension_dfs[[qqq]] <- data_extension
      
      
      
      
      #### qqq ends here
      
    }
    
    data_extension_full <- bind_rows(extension_dfs)
    
    store_dfs[[ww]] <- data_extension_full
    
  }
  
  additional_dfs <- bind_rows(store_dfs)
  dataframe_pooled <- rbind(df, additional_dfs)
  
  dataframe_pooled <- dataframe_pooled %>%
    mutate(across(where(is.character), as.factor)) 
  
  set.seed(42)
  FinalResults <- VarSelLCM::VarSelCluster(x = dataframe_pooled,
                                           gvals = num.clust,
                                           vbleSelec = vbleSelec,
                                           crit.varsel = crit.varsel,
                                           initModel = initModel,
                                           nbcores = nbcores,
                                           nbSmall = nbSmall,
                                           iterSmall = iterSmall,
                                           nbKeep = nbKeep,
                                           iterKeep = iterKeep,
                                           tolKeep = tolKeep) 
  
  results_values_final <- fitted(FinalResults)
  results_values <- results_values_final[1:nrow(df)]
  
  
  outcome <- list(results_values,
                  FinalResults)
  
  
  
  return(outcome)
  
  
  
  
  
}