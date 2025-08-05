#&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&
#                Functions for 04a_Summarizing-match-information.Rmd
#&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&

# ---------------------To summarize classification performance

createSummaryByKingdom <- function(results_classified, taxtable, marker){
  # Creates a summary table of classification performance by KINGDOM
  # Args:
  # results_classified: classified file with outcomes
  # taxtablename: name of the file holding the taxonomic summary for the reference database
  # Returns:
  # A table with kingdom as rows that has the percent of correct, incorrect, and unassigned
  #
  # group tax table by kingdom
  taxtable <- taxtable %>% 
    group_by(kingdom) %>% 
    summarise(n_seqs = sum(n_seqs),
              uniq_class = sum(uniq_class),
              uniq_order = sum(uniq_order),
              uniq_family = sum(uniq_family),
              uniq_genus = sum(uniq_genus),
              uniq_species = sum(uniq_species),
              .groups = "keep") %>% 
    filter(!is.na(kingdom))
  
  # create summary dataframe
  summary_table <- results_classified %>%
    group_by(query_kingdom) %>%
    #filter(!is.na(query_kingdom)) %>% 
    summarise(n = n(),
              n_correct = sum(outcome_kingdom, na.rm = T),
              n_incorrect = length(outcome_kingdom[which(outcome_kingdom_final == "incorrect")]),
              n_unassigned = length(outcome_kingdom[which(outcome_kingdom_final == "unassigned")]),
              # calculate percentages
              p_correct = round((n_correct * 100)/n, 2),
              p_incorrect = round((n_incorrect * 100)/n, 2),
              p_unassigned = round((n_unassigned * 100)/n, 2),
              check_is_100 = p_correct + p_unassigned + p_incorrect,
              marker = marker,
              .groups = "keep") %>% 
    left_join(taxtable, by = c("query_kingdom" = "kingdom")) %>% 
    arrange(query_kingdom) 
  
  # return summary table
  return(summary_table)
  # remove things not in use
  rm(taxtable, summary_table)
}

createSummaryByPhylum <- function(results_classified, taxtable, marker){
  # Creates a summary table of classification performance by PHYLUM
  # Args:
  # results_classified: classified file with outcomes
  # taxtablename: name of the file holding the taxonomic summary for the reference database
  # Returns:
  # A table with phyla as rows that has the percent of correct, incorrect, and unassigned
  # removes the phylum that had only 1 sequence in the reference database
  #
  # create summary dataframe
  summary_table <- results_classified %>%
    #filter(query_phylum != "phylum") %>% 
    group_by(query_kingdom, query_phylum) %>%
    summarise(n_correct = sum(outcome_phylum, na.rm = T),
              n_incorrect = length(outcome_phylum[which(outcome_phylum_final == "incorrect")]),
              n_unassigned = length(outcome_phylum[which(outcome_phylum_final == "unassigned")]),
              n = n(),
              .groups = "keep") %>% 
    left_join(taxtable, by = c("query_phylum" = "phylum")) %>% 
    mutate(p_correct = round((n_correct * 100)/n, 4),
           p_incorrect = round((n_incorrect * 100)/n, 4),
           p_unassigned = round((n_unassigned * 100)/n, 4),
           check_is_100 = p_correct + p_unassigned + p_incorrect,
           marker = marker) %>% 
    arrange(query_phylum) %>% 
    filter(n_seqs != 1)
  #
  # return final table
  return(summary_table)
  # remove things no in use
  rm(summary_table)
}

createSummaryByPhylumByTh <- function(results_classified, myth, phycount){
  # create a summary table of classification performance by phylum for different thresholds
  # TODO: check this functions and its arguments, specially how I get the n
  results_classified_count <- results_classified %>% 
    left_join(phycount, by = c("query_phylum" = "phylum"))
  mylist <- list()
  for(i in 1:length(myths)){
    print(paste("working on threshold ", i))
    class_table <- results_classified_count %>%
      filter(percent_identity >= myths[i]) %>% 
      group_by(query_phylum) %>%
      summarise(th = myths[i],
                n_seqs = unique(n),
                n_correct = sum(outcome_phylum, na.rm = T),
                n_incorrect = length(outcome_phylum[which(outcome_phylum_final == "incorrect")]),
                n_unassigned = length(outcome_phylum[which(outcome_phylum_final == "unassigned")]),
                p_correct = round((n_correct * 100)/n_seqs, 2),
                p_incorrect = round((n_incorrect * 100)/n_seqs, 2),
                p_unassigned = round((n_unassigned * 100)/n_seqs, 2),
                min_p_identity = min(percent_identity, na.rm = T),
                median_p_identity = median(percent_identity, na.rm = T)) %>% 
      arrange(query_phylum)
    class_table -> mylist[[paste(i)]]
  }
  mydf <- do.call("bind_rows", mylist)
  return(mydf)
}

summarizeSppMatchesByPhylum <- function(results_classified, taxtable, marker){
  
  # create summary dataframe
  summary_table <- results_classified %>%
    group_by(query_phylum) %>%
    summarise(n_correct = sum(outcome_species, na.rm = T),
              n = n(),
              n_incorrect = length(outcome_species[which(outcome_species_final == "incorrect")]),
              n_unassigned = length(outcome_species[which(outcome_species_final == "unassigned")]),
              min_p_identity = min(percent_identity, na.rm = T),
              median_p_identity = median(percent_identity, na.rm = T)) %>% 
    left_join(taxtable, by = c("query_phylum" = "phylum")) %>%     
    mutate(p_correct = round((n_correct * 100)/n, 2),
           p_incorrect = round((n_incorrect * 100)/n, 2),
           p_unassigned = round((n_unassigned * 100)/n, 2),
           marker = marker) %>% 
    arrange(query_phylum)
  # return table
  return(summary_table)
  # remove things no in use
  rm(taxtable)
}