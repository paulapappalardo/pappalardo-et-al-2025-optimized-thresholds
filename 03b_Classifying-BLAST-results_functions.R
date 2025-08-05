#&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&
#                       Functions for 03a_Classifying-BLAST-results.Rmd
#&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&

filterBlastResults <- function(results, n_to_keep, min_cov, min_length, max_evalue){
  # Keep only X filtered rows from blast results
  #
  # Args:
  # results: dataframe with blast results
  # n_to_keep: how many rows to keep after filtering - to speed up next steps
  # min_cov: minimum percent coverage 
  # min_length: minimum alignment length
  # max_evalue: maximum evalue to keep
  # How it works:
  # first, the function removes bad quality hits and blast to itself
  # then it slices part of the data to speed up computation later
  # TODO:  user needs to define min_cov, min_length, and max_evalue
  results_filtered <- results %>%
    filter(!(query_seqid == result_seqid)) %>%
    filter(percent_coverage >= min_cov, length >= min_length, evalue <= max_evalue) %>%
    group_by(query_seqid) %>% 
    slice_head(., n = n_to_keep)
  # return filtered dataset
  return(results_filtered)
}

tagIdenticalHits <- function(minidf){
  # Aim: identify which rows have identical similarity measures from BLAST result
  # Args
  #   minidf: subset of quality filtered BLAST results corresponding to one query_seq 
  # Notes: function meant to be used with group_by and group_map, grouping by query seq_id
  # 
  # Output: minidf with three extra columns:
  #   sim_values - string combining all the similarity measures
  #   tagged = TRUE in any of second or more rows will indicate if identical to first row (will be used by common ancestor function)
  #   best_check = "to check" for rows that had identical measures, and "is best" for the rest (will be used to split who needs common ancestor function)
  # set up columns we need
  working_df <- minidf %>% 
    mutate(sim_values = paste(evalue, bitscore, length, percent_coverage, nident, percent_identity, sep = "_"),
           tagged = NA) 
  # STEP 1: Loop by row to identify the rows that have similarity values identical to the first row
  # Note that this step will also tag T the hits with only one best hit
  for(i in 1:nrow(working_df)){
    #print(paste(working_df$query_seqid[1], "row", i, sep = " ")) # for debugging
    if (i == 1){
      answer <- T 
      working_df$tagged[1] <- answer 
    }
    else{
      answer <- working_df$sim_values[i] == working_df$sim_values[1]
      working_df$tagged[i] <- answer
    }
  }
  # STEP 2: add a column to separate the ones that had multiple hits with identical similarity measures
  tagged_df <- working_df %>% 
    mutate(best_check = ifelse(sum(tagged, na.rm = T) > 1, "to check", "is best")) 
  # remove things not in use
  rm(i, answer)
  # return final dataframe
  return(tagged_df)
}

addTaxToBlastResults <- function(midori_blast, midori_taxonomy){
  # Adds higher taxonomy to query and result sequences
  # Args:
  # midori_blast: dataframe with blast results against MIDORI, with columns for query_seqid and result_seqid
  # taxonomy: midori full taxonomy for your marker (extracted from MIDORI fasta names)
  #
  # simplify taxonomy to merge with blast results
  minitax <- midori_taxonomy %>% dplyr::select(fasta_names, kingdom, phylum, class, order, family, genus, species)
  
  # add taxonomy
  results <- midori_blast %>% 
    # add full taxonomy for query sequences
    left_join(minitax, by = c("query_seqid" = "fasta_names")) %>% 
    rename_with( .fn = function(.x){paste0("query_", .x)},
                 .cols = c(kingdom, phylum, class, order, family, genus, species)) %>%
    # add full taxonomy for result sequences
    left_join(minitax, by = c("result_seqid" = "fasta_names")) %>% 
    rename_with( .fn = function(.x){paste0("result_", .x)},
                 .cols = c(kingdom, phylum, class, order, family, genus, species)) %>%
    # tag hits to itself for BLAST performance analysis or debugging
    mutate(is_same = ifelse(query_seqid != result_seqid, "no", "yes")) 
    # remove rows with phylum == phylum
    #filter(query_phylum != "phylum" | is.na(query_phylum)) %>% 
    #filter(result_phylum != "phylum"| is.na(query_phylum))
  # return results
  return(results)
}

assign_unique <- function(vec){
  # Collapses unique values ignoring NAs
  # Args:
  # vec: a vector
  if(length(na.omit(vec)) == 0){ # check for a vector of ONLY NAs
    answer <- NA
  } else {
    answer <- paste(unique(na.omit(vec)), collapse = "-")
    #answer <- ifelse(grepl("-", answer), NA, answer)
  }
  return(answer)
}

assign_unique_conservative <- function(vec){
  # Function to assign taxonomic level IF similarity values are identical
  # Conservative, assumes that a NA compared with a true taxa level is NOT an agreement!
  # meant for higher taxonomic level (e.g., kingdom) where not having a name should not be allowed
  # last test on 2024-07-11
  # We have three scenarios: all NA, all tax levels (matching or not), mix of tax levels and NAs
  if(length(na.omit(vec)) == 0){ # check for a vector of ONLY NAs
    answer <- NA
  } else {if(sum(is.na(vec)) == 0){# check for vector of NO nas
    answer <- paste(unique(vec), collapse = "-") # different things separated by a dash
    answer <- ifelse(grepl("-", answer), NA, answer) # if there were different things make it NA
  } else{# there were some NAs implying conflict at high taxonomic level
    answer <- NA
  }
  }
  return(answer)
}

getCommonAncestor_benchmarking <- function(df_withtax){
  # Get common ancestor for identical matches in both a query and result sequences
  # Args:
  # df_withtax: dataframe with taxonomic columns for "result" sequences
  #
  df_nodup <- df_withtax %>% 
    filter(tagged == TRUE) %>% # only combine taxonomy for the ones with identical matches
    group_by(query_seqid) %>% 
    summarize(percent_identity = percent_identity[1],
              best_check = best_check[1],
              query_kingdom = query_kingdom[1],
              query_phylum = query_phylum[1],
              query_class = query_class[1],
              query_order = query_order[1],
              query_family = query_family[1],
              query_genus = query_genus[1],
              query_species = query_species[1],
              result_seqid = assign_unique(result_seqid),
              result_kingdom = assign_unique_conservative(result_kingdom),
              result_phylum = assign_unique_conservative(result_phylum),
              result_class = assign_unique_conservative(result_class),
              result_order = assign_unique_conservative(result_order),
              result_family = assign_unique_ancestor_double(vec_lower = result_family, vec_higher = result_order),
              result_genus = assign_unique_ancestor_double(vec_lower = result_genus, vec_higher = result_family),
              result_species = assign_unique_ancestor_double(vec_lower = result_species, vec_higher = result_genus))
  return(df_nodup)
}

assign_unique_ancestor_double <- function(vec_lower, vec_higher){
  # Function to assign taxonomic level IF there is agreement
  # an NA in a species belonging to the same genus means keep species
  # an NA in genus of same family as the unique genus means keep genus
  # re tested on 2024-07-11
  # Args:
  # vec_lower: lower taxonomic rank we are checking (e.g., species)
  # vec_higher: higher taxonomic rank we are checking (e.g., genus if species was the lower one)
  # 
  # We have three scenarios: all NA, all tax levels (matching or not), mix of tax levels and NAs
  if(length(na.omit(vec_lower)) == 0){ # check for a vector of ONLY NAs
    answer <- NA
  } else {if(sum(is.na(vec_lower)) == 0){# check for vector of NO nas
    answer <- paste(unique(vec_lower), collapse = "-")
    answer <- ifelse(grepl("-", answer), NA, answer)
  } else{# there were some NAs - now we need to look up higher taxonomic level to make a decision
    # higher taxonomic level needs to be unique and not NAs
    if(length(na.omit(unique(vec_higher))) == 1 & length(na.omit(vec_higher)) != 0){
      answer <- paste(na.omit(unique(vec_lower)), collapse = "-")
      answer <- ifelse(grepl("-", answer), NA, answer)
    } else {answer <- NA}
  }
  }
  return(answer)
}

#--------------------Functions to classify blast data

getOutcome <- function(mydf){
  # Classify assignment between query and result for different taxonomic levels
  # Args
  # mydf: filtered blast results with added taxonomy
  #
  # NOTE: that it will return NA when any of the taxonomic levels are missing (which happens in the NCBI taxonomy for some taxa)
  #
  mydf_ed <- mydf %>% 
    mutate(# code matches as "correct" = 1 or "incorrect" = 0
      outcome_kingdom = ifelse(query_kingdom == result_kingdom, 1, 0),
      outcome_phylum = ifelse(query_phylum == result_phylum, 1, 0),
      outcome_class = ifelse(query_class == result_class, 1, 0),
      outcome_order = ifelse(query_order == result_order, 1, 0),
      outcome_family = ifelse(query_family == result_family, 1, 0),
      outcome_genus = ifelse(query_genus == result_genus, 1, 0),
      outcome_species = ifelse(query_species == result_species, 1, 0)) 
  # return edited dataframe with outcome columns
  return(mydf_ed)
}

addFinalOutcome <- function(mydf){
  # Adds a new final outcome column that includes unassigned rows
  #   # Args
  #   # mydf: filtered blast results with added taxonomy, already classified
  mydf_ed <- mydf %>% 
    mutate(outcome_kingdom_final = case_when(outcome_kingdom == 1 ~ "correct",
                                             outcome_kingdom == 0 ~ "incorrect",
                                             is.na(outcome_kingdom) ~ "unassigned"),
           outcome_phylum_final = case_when(outcome_phylum == 1 ~ "correct",
                                            outcome_phylum == 0 &
                                              result_phylum == "phylum" ~ "unassigned",
                                            outcome_phylum == 0 &
                                              result_phylum != "phylum"~ "incorrect",
                                            is.na(outcome_phylum) ~ "unassigned"),
           outcome_class_final = case_when(outcome_class == 1 ~ "correct",
                                           outcome_class == 0 ~ "incorrect",
                                           is.na(outcome_class) ~ "unassigned"),
           outcome_order_final = case_when(outcome_order == 1 ~ "correct",
                                           outcome_order == 0 ~ "incorrect",
                                           is.na(outcome_order) ~ "unassigned"),
           outcome_family_final = case_when(outcome_family == 1 ~ "correct",
                                            outcome_family == 0 ~ "incorrect",
                                            is.na(outcome_family) ~ "unassigned"),
           outcome_genus_final = case_when(outcome_genus == 1 ~ "correct",
                                           outcome_genus == 0 ~ "incorrect",
                                           is.na(outcome_genus) ~ "unassigned"),
           outcome_species_final = case_when(outcome_species == 1 ~ "correct",
                                             outcome_species == 0 ~ "incorrect",
                                             is.na(outcome_species) ~ "unassigned"))
  # return edited dataframe with outcome columns
  return(mydf_ed)
}


