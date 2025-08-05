#&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&
#                Functions for 06_Testing-real-datasets.Rmd
#&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&


# function to loop over phyla and get error for different combinations of th and taxlevel
lookupGlobalError <- function(metrics, thistaxlevel, thisth){
  error_list <- list()
  for(i in myphyla){
    target <- metrics %>% 
      filter(taxa == i,
             taxlevel == thistaxlevel,
             th == thisth)
    thisphylum <- data.frame(phylum = i,
                             global_error = target$p_incorrect[1])
    thisphylum -> error_list[[i]]
  }
  alldata <- do.call("rbind", error_list)
  rownames(alldata) <- NULL
  return(alldata)
}

# Check BLAST result, apply quality filters, add similarity tags, and add taxonomy
getCheckedDataset <- function(blast_result){
  checked <- blast_result %>% 
    filterBlastResults(., n_to_keep = 30, min_cov = 95, min_length = 300, max_evalue = 0.01) %>% 
    group_by(query_seqid) %>% # first grouping if for the tagging function
    group_map(~ tagIdenticalHits(.x), .keep = T) %>% 
    do.call("bind_rows", .) %>% 
    left_join(taxonomy, by = c("result_seqid" = "fasta_names"))
  return(checked)
}

# get common ancestor (for 1 dataset, not for benchmarking)
getCommonAncestor <- function(df_withtax){#last test on 2024-08-30
  # Aim: condense BLAST results with identical similarity measures
  # Args
  #   minidf: subset tagged BLAST results with higher taxonomy for each query_seq 
  # (NEEDS columns result_seqid, kingdom, phylum, class, order, family, genus,
  #species, length, percent_coverage and percent_identity)
  # Dependencies: needs functions assign_unique, assign_unique_conservative,
  # and assign_unique_ancestor_double
  # Output: reduced dataframe with only the trusted tax levels for each unknown sequence
  #
  # First step: create a summarized dataset comparing taxonomic levels using custom made ancestor functions
  df_nodup <- df_withtax %>% 
    filter(tagged == TRUE) %>% # only combine taxonomy for the ones with identical matches
    group_by(query_seqid) %>% 
    summarize(result_seqid = assign_unique(result_seqid), # keep all match names with identical measure separated by dashes
              kingdom = assign_unique_conservative(kingdom), # if kingdom is not consistent, assign NA
              phylum = assign_unique_ancestor_double(vec_lower = phylum, vec_higher = kingdom),
              class = assign_unique_ancestor_double(vec_lower = class, vec_higher = phylum),
              order = assign_unique_ancestor_double(vec_lower = order, vec_higher = class),
              family = assign_unique_ancestor_double(vec_lower = family, vec_higher = order),
              genus = assign_unique_ancestor_double(vec_lower = genus, vec_higher = family),
              species = assign_unique_ancestor_double(vec_lower = species, vec_higher = genus),
              length = length[1],
              bitscore = bitscore[1],
              percent_coverage = percent_coverage[1],
              percent_identity = percent_identity[1],
              taxonomy_source = assign_unique(taxonomy_source)) 
  # Second step: if kingdom is NA, make everything NA
  #(in case some very weird case is out there...unlikely)
  df_nodup_checked <- df_nodup %>% 
    mutate(phylum = ifelse(is.na(kingdom), NA_character_, phylum),
           class = ifelse(is.na(kingdom), NA_character_, class),
           order = ifelse(is.na(kingdom), NA_character_, order),
           family = ifelse(is.na(kingdom), NA_character_, family),
           genus = ifelse(is.na(kingdom), NA_character_, genus),
           species = ifelse(is.na(kingdom), NA_character_, species)
    ) %>% 
    # make kingdom Unknown if it was NA so that it count in tables and works for making sciname
    mutate(kingdom = ifelse(is.na(kingdom), "Unknown", kingdom))
  return(df_nodup_checked)
}

# Pick final top hit using best shared approach
pickFinalBestShared <- function(checked_dataset){
  # get common ancestor for identical hits
  midori_mrca <- checked_dataset %>% 
    filter(best_check == "to check") %>% 
    getCommonAncestor(.)
  # get final best ID 
  midori_final <- checked_dataset %>% 
    filter(best_check != "to check") %>% 
    distinct(query_seqid, .keep_all = T) %>% 
    select(query_seqid, result_seqid, kingdom, phylum, class, order, family,
           genus, species, length, percent_coverage, percent_identity) %>%
    bind_rows(midori_mrca)
  
  return(midori_final)
}


addThresholds <- function(final_df, th_df, global_th){
  # clean and filter blast output
  # Args
  # final_df: final blast results
  # th_df: dataframe with thresholds to use for filters
  # global_th: global threshold to use for filters
  #
  # clean BLAST output
  final_df_ths <- final_df %>% 
    left_join(th_df, by = c("phylum" = "taxa")) %>% 
    mutate(optimized_1 = ifelse(percent_identity > best_th_1, "yes", "under th"),
           optimized_5 = ifelse(percent_identity > best_th_5, "yes", "under th"),
           global = ifelse(percent_identity > global_th, "yes", "under th")) %>% 
    filter(phylum != "phylum")
  # return clean dataset
  return(final_df_ths)
}

addDetectionLabels <- function(final_df, th_df, global_th){
  # add detection labels
  # Args
  # final_df: final blast results
  # th_df: dataframe with thresholds to use for filters;
  # it will change depending on the taxonomic level desired
  # (85% for phylum, 90% for family, 95% for genus, 98% for species (for COI)
  # global_th: global threshold to use for filters
  #
  # clean BLAST output
  final_df_ths <- final_df %>% 
    left_join(th_df, by = c("phylum" = "taxa")) %>% 
    mutate(optimized_1 = ifelse(percent_identity < best_th_1 | is.na(best_th_1),
                                "undetected", "detected"),
           optimized_5 = ifelse(percent_identity < best_th_5 | is.na(best_th_5),
                                "undetected", "detected"),
           global = ifelse(percent_identity < global_th, "undetected", "detected")) %>% 
    filter(phylum != "phylum")
  # return clean dataset
  return(final_df_ths)
}

tallyPhylum <- function(mydf){
  # Count OTUS depending on thresholds
  # Args:
  # mydf: is the dataframe with the detection labels
  tally_df <- mydf %>% 
    select(query_seqid, phylum, 
           optimized_1, optimized_5, global) %>% 
    gather(variable, value,
           -query_seqid, -phylum) %>% 
    group_by(variable, value) %>% 
    add_count(phylum, value) %>% 
    distinct(phylum, value, variable, n) %>% 
    ungroup() %>% 
    arrange(phylum)
  # return count data
  return(tally_df)
}

tallyOther <- function(mydf, taxlevel){
  # Count OTUS depending on thresholds for different taxleels
  # Args:
  # mydf: is the dataframe with the detection labels
  tally_df <- mydf %>% 
    select(query_seqid, phylum, !!sym(taxlevel), 
           optimized_1, optimized_5, global) %>% 
    gather(variable, value,
           -query_seqid, -phylum, -!!sym(taxlevel)) %>% 
    group_by(variable, value) %>% 
    add_count(!!sym(taxlevel), value) %>% 
    distinct(phylum, !!sym(taxlevel), value, variable, n) %>% 
    ungroup() %>% 
    arrange(phylum, !!sym(taxlevel))
  # return tallied file
  return(tally_df)
}



# nice plot format

niceplot_ppt <- theme_bw() +
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.title.x = element_text(face = "bold", size = 14,
                                    margin = margin(t = 20, r = 0, b = 0, l = 0)),
        axis.title.y = element_text(face = "bold", size = 14,
                                    margin = margin(t = 0, r = 20, b = 0, l = 0)),
        axis.text.x = element_text(size = 13, angle= 90, hjust= 1),
        axis.text.y = element_text(size = 13),
        axis.text = element_text(size = 14, color = "gray30"),
        axis.title = element_text(size = 14, color = "gray30"),
        legend.text = element_text(size = 13),
        legend.title = element_text(size = 13),
        legend.position = "right")

niceplot_MS <- theme_bw() +
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.title.x = element_text(face = "bold", size = 12),
                                    #margin = margin(t = 20, r = 0, b = 0, l = 0)),
        axis.title.y = element_text(face = "bold", size = 12),
                                    #margin = margin(t = 0, r = 20, b = 0, l = 0)),
        axis.text.x = element_text(size = 10, angle= 90, hjust= 1),
        axis.text.y = element_text(size = 10),
        axis.text = element_text(size = 11, color = "black"),
        axis.title = element_text(size = 11, color = "black"),
        legend.text = element_text(size = 12),
        legend.title = element_text(size = 12),
        legend.position = "right")

countThings_family <- function(tally_file, taxlevel, value_to_count){
  # count number of otus for a specified level
  global_yes <- tally_file %>%
    filter(variable == "global", value == value_to_count) %>% 
    rename(n_global= n) 
  
  optimized_yes_1 <- tally_file %>%
    filter(variable == "optimized_1", value == value_to_count) %>% 
    rename(n_optimized_1 = n) 
  
  optimized_yes_5 <- tally_file %>%
    filter(variable == "optimized_5", value == value_to_count) %>% 
    rename(n_optimized_5 = n) 
  
  n_otus <- global_yes %>%
    left_join(optimized_yes_1, by = c(taxlevel)) %>%
    left_join(optimized_yes_5, by = c(taxlevel)) %>% 
    select(phylum, family, n_global, n_optimized_1, n_optimized_5)
  
  return(n_otus)
}

countThings_genus <- function(tally_file, taxlevel, value_to_count){
  # count number of otus for a specified level
  global_yes <- tally_file %>%
    filter(variable == "global", value == value_to_count) %>% 
    rename(n_global= n) 
  
  optimized_yes_1 <- tally_file %>%
    filter(variable == "optimized_1", value == value_to_count) %>% 
    rename(n_optimized_1 = n) 
  
  optimized_yes_5 <- tally_file %>%
    filter(variable == "optimized_5", value == value_to_count) %>% 
    rename(n_optimized_5 = n) 
  
  n_otus <- global_yes %>%
    left_join(optimized_yes_1, by = c(taxlevel)) %>%
    left_join(optimized_yes_5, by = c(taxlevel)) %>% 
    select(phylum, genus, n_global, n_optimized_1, n_optimized_5)
  
  return(n_otus)
}

countThings_species <- function(tally_file, taxlevel, value_to_count){
  # count number of otus for a specified level
  global_yes <- tally_file %>%
    filter(variable == "global", value == value_to_count) %>% 
    rename(n_global= n) 
  
  optimized_yes_1 <- tally_file %>%
    filter(variable == "optimized_1", value == value_to_count) %>% 
    rename(n_optimized_1 = n) 
  
  optimized_yes_5 <- tally_file %>%
    filter(variable == "optimized_5", value == value_to_count) %>% 
    rename(n_optimized_5 = n) 
  
  n_otus <- global_yes %>%
    left_join(optimized_yes_1, by = c(taxlevel)) %>%
    left_join(optimized_yes_5, by = c(taxlevel)) %>% 
    select(phylum, species, n_global, n_optimized_1, n_optimized_5)
  
  return(n_otus)
}

makePlot_globVs1 <- function(counts_dataset){
  counts_dataset %>%   
    ggplot(., aes(x = n_global, y = n_optimized_1)) +
    geom_point(size = 4, fill = "#009E73", shape = 21, color = "black") +
    niceplot_MS +
    xlab("Global") +
    ylab("Optimized - error 1%") +
    scale_y_log10() + 
    scale_x_log10() +
    #ggtitle("Number of OTUS identified to Phylum") +
    geom_abline(slope = 1, linetype = "dashed") #+
    #geom_text(aes(label = phylum), hjust= 0.5,vjust= -1.5, size= 5, color = "gray30") 
}

makePlot_globVs5 <- function(counts_dataset){
  counts_dataset %>%   
    ggplot(., aes(x = n_global, y = n_optimized_5)) +
    geom_point(size = 4, fill = "#009E73", shape = 21, color = "black") +
    niceplot_MS +
    xlab("Global") +
    ylab("Optimized - error 5%") +
    scale_y_log10() + 
    scale_x_log10() +
    #ggtitle("Number of OTUS identified to Phylum") +
    geom_abline(slope = 1, linetype = "dashed") #+
    #geom_text(aes(label = phylum), hjust= 0.5,vjust= -1.5, size= 5, color = "gray30") 
}

makePlot_1Vs5 <- function(counts_dataset){
  counts_dataset %>%   
    ggplot(., aes(x = n_optimized_1, y = n_optimized_5)) +
    geom_point(size = 4, fill = "#009E73", shape = 21, color = "black") +
    niceplot_MS +
    xlab("Optimized - error 1%") +
    ylab("Optimized - error 5%") +
    scale_y_log10() + 
    scale_x_log10() +
    #ggtitle("Number of OTUS identified to Phylum") +
    geom_abline(slope = 1, linetype = "dashed") +
    geom_text(aes(label = phylum), hjust= 0.5,vjust= -1.5, size= 5, color = "gray30") 
}