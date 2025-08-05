#&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&
#                Functions for 05b_Finding-optimized-thresholds.Rmd
#&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&

# -----To calculate performance metrics and best thresholds

getMetricsByThreshold_phylum <- function(results_classified, myths){
  library(rlang)
  # Calculate percent correct, incorrect, and under threshold for Phylum level
  # Args:
  # results_classified: classified blast results
  # myths: vector with thresholds to loop over
  #
  phyla <- sort(unique(results_classified$query_phylum))
  mylist <- list()
  # for loop to run over thresholds
  for(j in phyla){
    for(i in 1:length(myths)){
      # filter taxa
      thistaxa <- results_classified %>%
        filter(query_phylum == j)
      # filter over threshold
      over_th <- thistaxa %>% 
        filter(percent_identity >= myths[i]) 
      # filter under threshold
      under_th <- thistaxa %>% 
        filter(percent_identity < myths[i])
      # count metrics of interest
      n_correct <- nrow(over_th %>% filter(outcome_phylum_final == "correct"))
      n_incorrect <- nrow(over_th %>% filter(outcome_phylum_final == "incorrect"))
      n_under <- nrow(under_th)
      # combine info and caculate metrics
      myresults <- data.frame(taxa = j,
                              taxlevel = "phylum",
                              th = myths[i],
                              n_under = n_under,
                              n_correct = n_correct,
                              n_incorrect = n_incorrect,
                              p_under_th = (nrow(under_th)*100)/nrow(thistaxa),
                              p_correct = (n_correct * 100)/nrow(over_th),
                              p_incorrect = (n_incorrect * 100)/nrow(over_th)) 
      
      myresults -> mylist[[paste(i, j)]]
      
    } 
  }
  mydf <- do.call("bind_rows", mylist)
  
  return(mydf)
}

getMetricsByThreshold <- function(results_classified, myths, alltaxlevels){
  library(rlang)
  # Calculate percent correct, incorrect, and under threshold
  # Args:
  # results_classified: classified blast results
  # myths: vector with thresholds to loop over
  # alltaxlevels: vector of tax levels to calculate stats 
  #
  phyla <- sort(unique(results_classified$query_phylum))
  mylist <- list()
  for(k in alltaxlevels){
    # column of interest
    thiscolumn <- paste("outcome_", k, "_final", sep = "")
    # for loop to run over thresholds
    for(j in phyla){
      for(i in 1:length(myths)){
        # filter taxa
        thistaxa <- results_classified %>%
          filter(query_phylum == j)
        # filter over threshold
        over_th <- thistaxa %>% 
          filter(percent_identity >= myths[i]) 
        # filter under threshold
        under_th <- thistaxa %>% 
          filter(percent_identity < myths[i])
        # count metrics of interest
        n_correct <- nrow(over_th %>% filter(!!sym(thiscolumn) == "correct"))
        n_incorrect <- nrow(over_th %>% filter(!!sym(thiscolumn) == "incorrect"))
        n_under <- nrow(under_th)
        
        # combine info and caculating metrics
        myresults <- data.frame(taxa = j,
                                taxlevel = k,
                                th = myths[i],
                                n_under = n_under,
                                n_correct = n_correct,
                                n_incorrect = n_incorrect,
                                p_under_th = (nrow(under_th)*100)/nrow(thistaxa),
                                p_correct = (n_correct * 100)/nrow(over_th),
                                p_incorrect = (n_incorrect * 100)/nrow(over_th)) 
        
        myresults -> mylist[[paste(i, j, k)]]
      } 
    }
  }
   results_df <- do.call("bind_rows", mylist) %>%
     mutate(f_taxlevel = factor(taxlevel, levels = c("phylum", "class", "order",
                                                   "family", "genus", "species")))
   # remove things not in use
   rm(mylist, thiscolumn, phyla, thistaxa, over_th, under_th, n_correct, n_incorrect, n_under)
   # return object
  return(results_df)
}

getThsDataframe <- function(metrics_df) {
  # Returns a dataframe with all the best thresholds for three error rates
  # Args
  # metrics_df: dataframe after running the getMetricsByThreshold() function
  #
  mydf <- metrics_df %>% 
    mutate(under_error_0 = ifelse(p_incorrect <= 0, "yes", "no"),
           under_error_1 = ifelse(p_incorrect <= 1, "yes", "no"),
           under_error_5 = ifelse(p_incorrect <= 5, "yes", "no"),
           under_error_10 = ifelse(p_incorrect <= 10, "yes", "no"),
           under_error_20 = ifelse(p_incorrect <= 20, "yes", "no")) %>% 
    group_by(taxa, taxlevel, marker, method) %>% 
    summarise(best_th_0 = getBestTh(th, under_error_0),
              best_th_1 = getBestTh(th, under_error_1),
              best_th_5 = getBestTh(th, under_error_5),
              best_th_10 = getBestTh(th, under_error_10),
              best_th_20 = getBestTh(th, under_error_20)) %>% 
    arrange(taxa, match(taxlevel, c("phylum", "class", "order", "family", "genus", "species")))
  return(mydf)
}

getBestTh <- function(th, under_error){
  # Calculates the best threshold for a specified error rate
  # Args
  # th: column with thresholds
  # under_error: column that indicates if the p_incorrect is under the desired error for that th
  #
  for(i in 1:length(th)){
    best_th <- th[i]
    print(i)
    if(is.na(under_error[i])){best_th <- NA}
    else{
      if(under_error[i] == "no"){best_th <- NA}
      if(under_error[i] == "yes") break
    }
    
  }
  return(best_th)
}

