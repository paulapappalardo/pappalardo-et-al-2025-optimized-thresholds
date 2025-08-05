#&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&
#                       Functions for 02a_Subset-test-sequences.Rmd
#&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&

filterOutTerrestrial <- function(mydf){
  # Function to filter out marine taxa 
  #
  # Args:
  # mydf: dataframe with sequence information and higher taxonomic levels
  # define mammals to keep
  good_mammals <- mydf %>%
    filter(class == "Mammalia") %>%
    filter(order %in% c("Carnivora", "Sirenia", "Artiodactyla")) %>% 
    mutate(tag = case_when(order == "Sirenia" ~ "keep",
                           order == "Carnivora" &
                             family %in% c("Otariidae", "Odobenidae", "Phocidae", "Mustelidae", "Ursidae") ~ "keep",
                           order == "Artiodactyla" &
                             family %in% c("Balaenidae", "Balaenopteridae", "Eschrichtiidae", "Neobalaenidae", "Delphinidae",
                                           "Iniidae", "Lipotidae", "Monodontidae", "Phocoenidae", "Physeteridae", "Platanistidae",
                                           "Pontoporiidae", "Ziphiidae") ~ "keep",
                           T ~ "ignore")) %>%
    filter(tag == "keep" | is.na(tag)) %>% 
    select(-tag)
  # filter out mostly terrestrial clades
  mydf_filtered <- mydf %>% 
    dplyr::mutate(to_filter_out = case_when(grepl("Arachnida_6854", fasta_names) |
                                              grepl("Aves_8782", fasta_names) |
                                              grepl("Chilopoda_7540", fasta_names) |
                                              grepl("Collembola_30001", fasta_names) |
                                              grepl("Diplopoda_7553", fasta_names) |
                                              grepl("Insecta_50557", fasta_names) |
                                              grepl("Lepidosauria_8504", fasta_names) |
                                              #grepl("Mammalia_40674", fasta_names) |
                                              grepl("Crocodylia_1294634", fasta_names) |
                                              grepl("Testudines_8459", fasta_names) |
                                              grepl("Crocodylia_1294634", fasta_names) |
                                              grepl("Bryopsida_3214", fasta_names) |
                                              grepl("Magnoliopsida_3398", fasta_names) |
                                              grepl("Amphibia_8292", fasta_names) ~ "remove",
                                            T ~ "keep")) %>% 
    dplyr::filter(to_filter_out == "keep") %>% 
    dplyr::select(-to_filter_out) %>% 
    dplyr::filter(class != "Mammalia" | is.na(class)) %>% 
    dplyr::bind_rows(., good_mammals) 
  # return filter dataset
  return(mydf_filtered)
}

