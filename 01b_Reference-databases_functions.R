#&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&
#                       Functions for 01a_Reference-database.Rmd
#&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&

#---------------------------------------OBJECTS WE NEED ----------------------------------

#----vector of things that are not species with binomial names
not_species <- c("Unionid sp.", "Avian schistosomatid", "Synodontinae BOLD:AAE4183",
                 "Gobiidae AUST", "Naididae 4D-21004-1", "Styelidae ESC-1", "Styelidae CA-2",
                 "Styelidae EST-2", "Styelidae EST-MI", "Ammotheidae MNHN", "Hyperiopsidae HypC269",
                 "Lepechinellidae DZMB-HH", "Stegocephalidae SteC270", "Nereididae SERC",
                 "Cyprididae sp", "Cerithidea (Cerithideopsilla)", "Nais communis/variabilis",
                 "Mysida sp.", "Megascolecid sp.", "Echinorhynchida sp.", "Amynthas GD201107-11",
                 "Bennelongia cuensis sensu lato RS150",  "Conus 'nivifer' DFD-2004", 
                 "Ensis minor sensu Dall (1899)", "Hexamermis Janzen2874", 
                 "Melanoides nyassana/polymorpha", "Mermis Janzen1912",
                 "Schistosoma haematobium/mattheei hybrid", "Abudefduf sp",
                 "Acanthaluteres sp", "Acanthemblemaria sp", "Amynthas GD201107",
                 "Bugulina FHL", "blastoBioLep01 BioLep441", "Augochloropsis ARG01",
                 "Hyposoter INB-20DHJ02", "Ogmoelachertus Hansson21", "Olesicampe Malaise2544",
                 "Psilosticha AH01", "Rhagovelia SADR05", "Charops WahlJ/H", "Psilosticha AH01",
                 "Rhagovelia SADR05", "Strumigenys AAM6580", "Americabaetis SADR07",
                 "Hyposoter INB-42DHJ06", "Celaenorrhinus Burns01", "Dichromodes AH08Au",
                 "Isochromodes AH34Ec", "Pheidole ADM0419", "Scythris JFL050", "Strepsicrates Brown37",
                 "Trachymyrmex JTL003", "Amelora AH04", "Anochetus YT01", "Atratomorpha icl01",
                 "Blastobasis AUS3", "Camponotus MG009", "Campoplex NV-09DHJ05", 
                 "Camelobaetidius SADR02", "Vannella sp", "Callitettix sp", "Cicurina sp",
                 "Colochirus sp", "Georissa sp", "Lebertia sp0942A", "Limnesia sp0936BC",
                 "Piona sp0934B", "cf. Laternula", "cf. Pseudotrachya", "Plumularioidea",
                 "Anopheles Anopheles", "Leptosciarella Leptosciarella","Opisthostoma Plectostoma",
                 "Leptosciarella Leptospina", "Hylaeus Deranchylaeus", "Culicoides Avaritia",
                 "Chelonus Microchelonus", "Chilostoma Josephinella", "Culex Melanoconion",
                 "Meloe Lampromeloe", "Zavrelimyia Paramerina", "Truplaya Truplaya", "Acanthanura n.",
                 "Aculops GZ18", "Agaon n.", "Amynthas AH201601", "Amynthas AH201608",
                 "Amynthas AH201610", "Amynthas GX201318", "Amynthas GX201319", "Amynthas GZ201101",
                 "Amynthas GZ201609", "Amynthas GZ201610", "Amynthas GZ201611", "Amynthas JX201311",
                 "Amynthas JX201313", "Amynthas ZJ201515", "Amynthas ZJ201518", "Bathyraja n.",
                 "Cepheuptychia n.", "Bolitoglossa n.", "Blepiarda pr.", "Calliphora n.",
                 "Calyptogena n.", "Camponotus n.", "Cepheuptychia n.", "Ceratitis n.",
                 "Ceratopsyche n.", "Ceratosolen n.", "Aconophora n.", "Acronicta prob.",
                 "Agelenopsis n.",  "Amata pr.", "Chrysso n.",  "Closterocerus n.",
                 "Coleophora n.",   "Coptochirus n.", "Ctenoplectrina n.", "Cyamobolus pr.",
                 "Dasylagon n.", "Dolichogenidea n.", "Dolichoris n." , "Eupristina n.",
                 "Eusandalum n.", "Ferrisia n.", "Hanseniella n.", "Hoplopleura n." ,
                 "Hydropsyche n.",  "Hypothyris n.", "Kradibia n." , "Lacunopsis MG98.09",
                 "Laphria n.",  "Liporrhopalum n.","Lophoptera pr.","Magneuptychia n."  , 
                 "Mexipsyche n.", "Microdytes n." ,  "Microplitis n.", "Mompha n." ,
                 "Mycocepurus n.", "Myrmecocystus n.","Myrmica n.",  "Nechyrus pr.",
                 "Neotrichobius n." ,  "Olivenebula prob.", "Pedaliodes n.",  "Pegoscapus n.",
                 "Pemphigus n.",  "Platyscapa n.","Plebeia cfr.",  "Poecilimon n.", 
                 "Polyommatus n." ,  "Poropterus pr." , "Provanna n.",  "Pseudomigadops n.",
                 "Rakaia n.", "Rhagoletis n.", "Scirtothrips n." , "Sericomyrmex n." ,
                 "Snellenius n.","Stenopelmatus n." ,  "Tetrapus n." ,   "Thorius n.",
                 "Trichodesma n.",   "Trichomacronema n.","Tricula MG96.04",  "Trigonopterus pr." ,
                 "Waterstoniella n.",  "Wiebesia n.", "cf. Ameghinomya",  "cf. Aschema",
                 "cf. Cephalothrix",  "cf. Cerebratulus", "cf. Conus", "cf. Lineus",
                 "cf. Lophaster",  "cf. Megapallifera",  "cf. Niveria" ,  "cf. Ophioplinthus" ,
                 "cf. Parvicirrus" ,  "cf. Philomycus" ,"cf. Senostoma", "cf. Trichotropis",
                 "Cinygmula spJMW3", "Clinocentrus 1",  "Coleophora TAB90",  "Lacunopsis MG98.09",
                 "Trachymyrmex ACJ4175" ,"Tricula MG96.04") 

#----object including problematic labels indicating not true species with binomial names
problematics <- " sp.| Sp.|sp__|_sp_|_sp__| ssp.| cf.|cf. |unclassified| unspecified|aff. | aff.| environmental| x | ssp.|_x_|hybrid| X |n.sp.|n. sp.|n._sp._| nr.| gr. | gen.| unclassified| unspecified|aff. | NEGV| Janzen|X'|BioLep|] |nematodeJanzen01|uncultured| lineage |inae  |Malaise|Hansson|Poole|Wood| Deans| Browns| Burns| Montero| Shima|idae "

#----vector of non marine taxa
nonmarine_taxa <- c("Arachnida", "Aves", "Chilopoda", "Collembola", "Diplopoda",
                    "Insecta", "Lepidosauria", "Crocodylia", "Testudines",
                    "Bryopsida", "Magnoliopsida", "Amphibia")

#----vector of strings not being true Genus names
not_a_genus <- c("Unionid", "parasitoid", "Histerid", "Stomatopod", "Megascolecid",
                 "Helicarionid", "Placozoan", "Helicarionid", "Lysianassoidea",
                 "Echinorhynchida", "Necrosciinae", "Nemertean", "Oligochaeta",
                 "Stomatopoda", "Gammaridea", "nr.", "Majoidea", "Brachyura",
                 "Caridea", "invertebrate", "cf.", "Hyalid", "Acari", "Caprellidea",
                 "Oestroidea", "Maxillopoda", "Paguroidea", "Sipuncula", "bird", 
                 "mammal", "fish", "Elasmobranchii", "Eumalacostraca", "Insecta",
                 "aff.", "Gastropoda", "Zygoptera", "Diplopoda", "reptant", "Trochoidea",
                 "Avian", "Lineiform", "Digenea", "Hoplonemertea", "Ophioninae", "Serpentes",
                 "Crustacea", "Polychelida", "Neoptera", "Hexapoda", "Myriapoda", "Eupulmonata",
                 "teleost", "Heteroptera")

#---------------------------------------FUNCTIONS----------------------------------

parseMidoriFastaNames <- function(fasta_file){
  # Parse midori names from fasta file
  # Args:
  # fasta_file: fasta file downloaded from https://reference-midori.info/download.php#
  midori_names <- data.frame(fasta_names = names(fasta_file)) %>% 
    mutate(accnumb = str_sub(fasta_names, 1, 8),
           clean_name = str_split_fixed(fasta_names, "root_1;", 2)[,2]) %>% 
    mutate(kingdom_string = str_split_fixed(clean_name, ";", 2)[, 1],
           kingdom = str_split_fixed(kingdom_string, "_", 2)[, 1],
           phylum_string = str_split_fixed(clean_name, ";", 3)[, 2],
           phylum = str_split_fixed(phylum_string, "_", 2)[, 1],
           class_string = str_split_fixed(clean_name, ";", 4)[, 3],
           class = str_split_fixed(class_string, "_", 2)[, 1],
           order_string = str_split_fixed(clean_name, ";", 5)[, 4],
           order = str_split_fixed(order_string, "_", 2)[, 1],
           family_string = str_split_fixed(clean_name, ";", 6)[, 5],
           family = str_split_fixed(family_string, "_", 2)[, 1],
           genus_string = str_split_fixed(clean_name, ";", 7)[, 6],
           genus = str_split_fixed(genus_string, "_", 2)[, 1],
           sciname_string = str_split_fixed(clean_name, ";", 8)[, 7],
           sciname = str_replace_all(paste(str_split_fixed(sciname_string, "_", 3)[, 1],
                                           str_split_fixed(sciname_string, "_", 3)[, 2]), "_", " "),
           order = ifelse(order == "order", NA, order),
           class = ifelse(class == "class", NA, class),
           family = ifelse(family == "family", NA, family),
           genus = ifelse(genus == "genus", NA, genus),
           # identify hybrids to remove them later
           hybrids = ifelse(grepl("_x_", sciname_string, fixed = T) |
                              grepl("_X_", sciname_string, fixed = T), "yes", "no")) %>% 
    mutate(hybrids = ifelse(accnumb == "MH168702", "yes", hybrids))
  return(midori_names) # output is a dataframe
}

cleanMidoriGenusName <- function(mydf){
  # clean MIDORI column for genus
  # Args:
  # mydf: dataframe from function parseMidoriFastaNames
  mydf_clean <- mydf %>% 
    mutate(genus_helper = str_split_fixed(genus_string, "_", 2)[,1],
           genus = case_when(genus_helper == "genus" ~ NA_character_,
                             genus_helper == "A" ~ NA_character_,
                             genus == "Cato484819" ~ "Catogenus",
                             genus == "Atta41095" ~ "Attagenus",
                             genus == "Homolo1505607" ~ "Homologenus",
                             genus == "Oresi1457121" ~ "Oresigenus",
                             genus == "Dictyo909448" ~ "Dictyogenus",
                             genus == "Talorchestia." ~ "Talorchestia",
                             sciname == "x Hesperotropsis" ~ "Hesperotropsis",
                             genus == "cf." ~ NA_character_,
                             sciname == "Pararhinichthys bowersi" ~ "Pararhinichthys",
                             sciname == "Woodsia meyerwaardeni" ~ "Woodsia",
                             sciname == "Rupornis magnirostris" ~ "Rupornis",
                             sciname == "Limnoasellus poberezhnii" ~ "Limnoasellus",
                             sciname == "Janzenia gauldi" ~ "Janzenia",
                             sciname == "Dausara latiterminalis" ~ "Dausara",
                             sciname == "Pseudonoorda nigropunctalis" ~ "Pseudonoorda",
                             sciname == "Choroterpides apiculata" ~ "Choroterpides",
                             genus == "Woodiphora" ~ "Woodiphora",
                             genus %in% c("Paragamasus s. l.", "Archipini New Genus 9",
                                          "LepidopteraGEN", "PodocopidGEN", "DromiidGEN",
                                          "PodocopidGEN", "DromiidGEN")  ~ NA_character_,
                             grepl("Pseudo_nitzschia_", fasta_names) ~ "Pseudo-nitzschia",
                             grepl("iniGEN", genus) ~ NA_character_,
                             grepl("idaeGEN", genus) ~ NA_character_,
                             grepl("Pharaphodius", sciname) ~ "Pharaphodius",
                             grepl("Pararhinoleucophenga", sciname) ~ "Pararhinoleucophenga",
                             grepl("Wood", genus, fixed = T)  ~ NA_character_,
                             grepl("BioLep", genus_helper, fixed = T) |
                               grepl("gen.", genus_helper, fixed = T) |
                               grepl("inaeGEN", genus_helper, fixed = T) |
                               grepl("Janzen", genus_helper, fixed = T) |
                               grepl("inae  ", genus_helper, fixed = T) |
                               grepl("Malaise", genus_helper, fixed = T) |
                               grepl("Hansson", genus_helper, fixed = T) |
                               grepl("Poole", genus_helper, fixed = T) |
                               grepl(" Deans", genus_helper, fixed = T) |
                               grepl(" Browns", genus_helper, fixed = T) |
                               grepl(" Burns", genus_helper, fixed = T) |
                               grepl(" Montero", genus_helper, fixed = T) |
                               grepl(" Shima", genus_helper, fixed = T) |
                               grepl("idae ", genus_helper, fixed = T) ~ NA_character_,
                              TRUE ~ genus_helper)) %>% 
    select(-genus_helper) 
  return(mydf_clean)
  # check use
  #View(midori_names  %>% distinct(genus, genus_helper, genus_string))
}

cleanMidoriSpeciesName <- function(mydf){
  # clean MIDORI column for species
  # Args:
  # mydf: dataframe from function parseMidoriFastaNames
  # TODO: to find new problems in new databases
  #1) search for unexpected characters in species names (., _, -, numbers)
  #2) search for endings like "idae"
  #3) search for unusual things with three strings instead of the expected two
  #4) I am ignoring some issues with numbers at the end of species names in terrestrial insects since they will be filtered out
  #
  mydf_clean <- mydf %>% 
    mutate(species = case_when(sciname == "Anonyx lilljeborgii" ~ "Anonyx lilljeborgi",
                               sciname == "Ampelisca eschrictii" ~ "Ampelisca eschrichtii",
                               accnumb == "MK128294" ~ "Apoda y-inversa",
                               sciname == "Creagrura nigripesDHJ03" ~ "Creagrura nigripes",
                               sciname == "Quietula y" ~ "Quietula y-cauda",
                               sciname == "Aedes w" ~ "Aedes w-albus",
                               sciname == "Agonopterix l" ~ "Agonopterix l-nigrum",
                               sciname == "Apantesis f" ~ "Apantesis f-pallida",
                               sciname == "Coenotephria tophaceataAH01It" |
                                 sciname == "Coenotephria tophaceataAH02Sp" ~ "Coenotephria tophaceata",
                               sciname == "Lygephila craccae1" | sciname == "Lygephila craccae2" ~ "Lygephila craccae",
                               sciname == "Spilarctia casigneta1" |
                                 sciname == "Spilarctia casigneta2" |
                                 sciname == "Spilarctia casigneta3" ~ "Spilarctia casigneta",
                               sciname == "Woodsia meyerwaardeni" ~ "Woodsia meyerwaardeni",
                               sciname == "Pararhinichthys bowersi" ~ "Pararhinichthys bowersi",
                               sciname == "Rupornis magnirostris" ~ "Rupornis magnirostris",
                               sciname == "Pharaphodius impurus" ~ "Pharaphodius impurus",
                               sciname == "Pharaphodius marginellus" ~ "Pharaphodius marginellus",
                               sciname == "Pharaphodius rubricosus" ~ "Pharaphodius rubricosus",
                               sciname == "Janzenia gauldi" ~ "Janzenia gauldi",
                               sciname == "Dausara latiterminalis" ~ "Dausara latiterminalis",
                               sciname == "Pseudonoorda nigropunctalis" ~ "Pseudonoorda nigropunctalis",
                               sciname == "Choroterpides apiculata" ~ "Choroterpides apiculata",
                               sciname %in% c("Aderidae_incertae_sedis PBBC-RESL-11", "Agromyza spBOLDACR0495", "Aleyrodidae_incertae_sedis PBBC-RESL-8",
                                              "Cinara (Cinara)", "Allodiopsis JKJ-spA", "Brevicornu JKJ-spC") ~ NA_character_,
                               sciname %in% c("Abaies albulaDHJ01", "Abaies albulaDHJ02") ~ "Abaies albula", 
                               sciname %in% c("Achryson surinamumAS1", "Achryson surinamumAS2") ~ "Achryson surinamum", 
                               grepl("Pseudo_nitzschia_subcurvata", fasta_names) ~ "Pseudo-nitzschia subcurvata",
                               grepl("Pseudo_nitzschia_cuspidata", fasta_names) ~ "Pseudo-nitzschia cuspidata",
                               grepl("Pseudo_nitzschia_fryxelliana", fasta_names) ~ "Pseudo-nitzschia fryxelliana",
                               grepl("Pseudo_nitzschia_hasleana", fasta_names) ~ "Pseudo-nitzschia hasleana",
                               grepl("Pseudo_nitzschia_lineola", fasta_names) ~ "Pseudo-nitzschia lineola",
                               grepl("Pseudo_nitzschia_plurisecta", fasta_names) ~ "Pseudo-nitzschia plurisecta",
                               grepl("Pseudo_nitzschia_sp._A2ni_", fasta_names) ~ NA_character_,
                               grepl("Pseudo_nitzschia_abrensis", fasta_names) ~ "Pseudo-nitzschia abrensis",
                               grepl("Pseudo_nitzschia_sabit", fasta_names) ~ "Pseudo-nitzschia sabit",
                               grepl("Pseudo_nitzschia_multistriata", fasta_names) ~ "Pseudo-nitzschia multistriata",
                               grepl("Pseudo_nitzschia_brasiliana", fasta_names) ~ "Pseudo-nitzschia brasiliana",
                               grepl("Pseudo_nitzschia_delicatissima", fasta_names) ~ "Pseudo-nitzschia delicatissima",
                               grepl("Pseudo_nitzschia_multiseries", fasta_names) ~ "Pseudo-nitzschia multiseries",
                               grepl("Pseudo_nitzschia_pungens", fasta_names) ~ "Pseudo-nitzschia pungens",
                               grepl("Pseudo_nitzschia_circumpora", fasta_names) ~ "Pseudo-nitzschia circumpora",
                               grepl("Pseudo_nitzschia_lundholmiae", fasta_names) ~ "Pseudo-nitzschia lundholmiae",
                               grepl("Pseudo_nitzschia_batesiana", fasta_names) ~ "Pseudo-nitzschia batesiana",
                               grepl("Pseudo_nitzschia_fukuyoi", fasta_names) ~ "Pseudo-nitzschia fukuyoi",
                               grepl("Pseudo_nitzschia_bipertita", fasta_names) ~ "Pseudo-nitzschia bipertita",
                               grepl("Pseudo_nitzschia_kodamae", fasta_names) ~ "Pseudo-nitzschia kodamae",
                               grepl("Pseudo_nitzschia_caciantha", fasta_names) ~ "Pseudo-nitzschia caciantha",
                               grepl("Pseudo_nitzschia_decipiens", fasta_names) ~ "Pseudo-nitzschia decipiens",
                               grepl("Pseudo_nitzschia_subpacifica", fasta_names) ~ "Pseudo-nitzschia subpacifica",
                               grepl("Pseudo_nitzschia_pseudodelicatissima", fasta_names) ~ "Pseudo-nitzschia pseudodelicatissima",
                               grepl("Pseudo_nitzschia_subfraudulenta", fasta_names) ~ "Pseudo-nitzschia subfraudulenta",
                               grepl("Pseudo_nitzschia_micropora", fasta_names) ~ "Pseudo-nitzschia micropora",
                               grepl("Pararhinoleucophenga", sciname) ~ sciname,
                               grepl(" sp.", sciname, fixed = T) |
                                 grepl("BioLep", sciname, fixed = T) |
                                 grepl(" Sp.", sciname, fixed = T) |
                                 grepl("sp__", sciname, fixed = T) |
                                 grepl("_sp_", sciname, fixed = T) |
                                 grepl(" ssp.", sciname, fixed = T) |
                                 grepl("_sp__", sciname, fixed = T) |
                                 grepl("__[", sciname, fixed = T) |
                                 grepl(" cf.", sciname, fixed = T) |
                                 grepl("unclassified", sciname, fixed = T) |
                                 grepl("unspecified", sciname, fixed = T) |
                                 grepl("aff.", sciname, fixed = T) |
                                 grepl(" x ", sciname, fixed = T) |
                                 grepl(" X ", sciname, fixed = T) |
                                 grepl("nr.", sciname, fixed = T) |
                                 grepl("gr.", sciname, fixed = T) |
                                 grepl("n.sp.", sciname, fixed = T) |
                                 grepl("gen.", sciname, fixed = T) |
                                 grepl(" NEGV", sciname, fixed = T) |
                                 grepl("Janzen", sciname, fixed = T) |
                                 grepl("X'", sciname, fixed = T) |
                                 grepl("] ", sciname, fixed = T) |
                                 grepl("nematodeJanzen01", sciname, fixed = T) |
                                 grepl("lineage", sciname, fixed = T) |
                                 grepl("inae  ", sciname, fixed = T) |
                                 grepl("Malaise", sciname, fixed = T) |
                                 grepl(" malaise", sciname, fixed = T) |
                                 grepl("Hansson", sciname, fixed = T) |
                                 grepl("Poole", sciname, fixed = T) |
                                 grepl("Wood", sciname, fixed = T) |
                                 grepl(" MAS0", sciname, fixed = T) |
                                 grepl(" Deans", sciname, fixed = T) |
                                 grepl(" Browns", sciname, fixed = T) |
                                 grepl(" Burns", sciname, fixed = T) |
                                 grepl(" Montero", sciname, fixed = T) |
                                 grepl(" Shima", sciname, fixed = T) |
                                 grepl("idae ", sciname, fixed = T) ~ NA_character_,
                               is.na(genus) | genus == "" ~ NA_character_,
                               str_split_fixed(sciname, " ", 2)[,2] == "" ~ NA_character_,
                               str_split_fixed(sciname, " ", 2)[,2] == "sp" ~ NA_character_,
                               sciname %in% not_species ~ NA_character_,
                               TRUE ~ paste(str_split_fixed(sciname, " ", 3)[, 1],
                                            str_split_fixed(sciname, " ", 3)[, 2],
                                            sep = " "))) %>% 
    select(!ends_with("string")) %>% 
    mutate(species = ifelse(grepl("_incertae_sedis", species, fixed = T), NA_character_, species)) %>% 
    select(fasta_names, accnumb, sciname, kingdom, phylum, class, order, family, genus, species, hybrids, seq_len, n_ambig, p_ambig, sequence)
  # return final dataframe
  return(mydf_clean)
  
}

assignKingdom <- function(mydf){
  # Adds a column with kingdom based on other taxonomic levels
  #
  # Args:
  #   dataframe including columns with higher taxonomic (phylum, class, order, family, genus, species)
  # Returns:
  #   The same dataframe with an extra column for kingdom
  #
  mydf_ed <- mydf %>% 
    mutate(kingdom = case_when(species == "Diphylleia rotans" ~ "Plantae",
                               sciname == "Protostomia sp" | sciname == "Protostomia sp." ~ "Animalia",
                               sciname == "Amoebozoa sp" | sciname == "Amoebozoa sp." ~ "Protozoa",
                               sciname == "Chromera velia" ~ "Chromista",
                               sciname == "Ancyromonas sigmoides" ~ "Protozoa",
                               sciname == "Limnognathia maerski" ~ "Animalia",
                               genus == "Lithomelissa" ~ "Chromista",
                               species %in% c("x Hesperotropsis", "Hesperotropsis leylandii") ~ "Plantae",
                               sciname %in% c("Stramenopiles sp", "Rhizaria sp", "Stramenopiles sp.") ~ "Chromista",
                               species %in% c("Schizocladia ischiensis", "Chrysoparadoxa australica", "Ancoracysta twista", "Colponema vietnamica", "Actinophrys sol", "Palpitomonas bilix", "Colponema vietnamica", "Phaeosaccion collinsii") ~ "Chromista",
                               species %in% c("Microheliella maris") ~ "Animalia",
                               species %in% c("Acavomonas peruviana", "Hyphochytrium catenoides") ~ "Chromista",
                               species %in% c("Amoeboaphelidium protococcarum") ~ "Fungi",
                               species %in% c("Thecamonas trahens", "Ministeria vibrans") ~ "Protozoa",
                               phylum %in% c("Acanthocephala", "Annelida", "Arthropoda", "Brachiopoda", "Bryozoa",
                                             "Chaetognatha", "Chordata", "Cnidaria", "Ctenophora",
                                             "Cycliophora", "Dicyemida", "Echinodermata", "Entoprocta",
                                             "Gastrotricha", "Gnathostomulida", "Hemichordata", "Kinorhyncha",
                                             "Mollusca", "Nematoda", "Nematomorpha", "Nemertea", "Onychophora",
                                             "Orthonectida", "Phoronida", "Placozoa", "Platyhelminthes",
                                             "Porifera", "Priapulida", "Rotifera", "Sipuncula", "Tardigrada", "Xenacoelomorpha") ~ "Animalia",
                               phylum %in% c("Apicomplexa", "Bacillariophyta", "Bigyra", "Cercozoa",
                                             "Ciliophora", "Cryptophyta", "Endomyxa", "Foraminifera",
                                             "Haptophyta", "Myzozoa", "Ochrophyta", "Oomycota", "Perkinsozoa") ~ "Chromista",
                               phylum %in% c("Ascomycota", "Basidiomycota", "Blastocladiomycota", "Chytridiomycota",
                                             "Cryptomycota", "Mucoromycota", "Zoopagomycota") ~ "Fungi",
                               phylum %in% c("Chlorophyta", "Prasinodermophyta", "Rhodophyta", "Streptophyta") ~ "Plantae",
                               phylum %in% c("Amoebozoa", "Choanoflagellata", "Choanozoa", "Discosea",
                                             "Euglenozoa", "Evosea", "Hemimastigophora", "Heterolobosea",
                                             "Imbricatea", "Microsporidia", "Picozoa", "Sulcozoa", "Tubulinea") ~ "Protozoa",
                               grepl("Ascomycota", sciname) ~ "Fungi",
                               grepl("fungal sp", sciname) ~ "Fungi",
                               class %in% c("Centroplasthelida") ~ "Protozoa",
                               (is.na(kingdom) | kingdom == "Eukaryota" | kingdom == "NA") & class == "Ichthyosporea" ~ "Protozoa",
                               (is.na(kingdom) | kingdom == "Eukaryota" | kingdom == "NA")  & class == "Dinophyceae" ~ "Chromista",
                               (is.na(kingdom) | kingdom == "Eukaryota" | kingdom == "NA")  & class == "Phaeophyceae" ~ "Chromista",
                               (is.na(kingdom) | kingdom == "Eukaryota" | kingdom == "NA")  & class == "Chrysophyceae" ~ "Chromista",
                               (is.na(kingdom) | kingdom == "Eukaryota" | kingdom == "NA")  & class == "Dictyochophyceae" ~ "Chromista",
                               (is.na(kingdom) | kingdom == "Eukaryota" | kingdom == "NA")  & class == "Eustigmatophyceae" ~ "Chromista",
                               (is.na(kingdom) | kingdom == "Eukaryota" | kingdom == "NA")  & class == "Raphidophyceae" ~ "Chromista",
                               (is.na(kingdom) | kingdom == "Eukaryota" | kingdom == "NA")  & class == "Synurophyceae" ~ "Chromista",
                               (is.na(kingdom) | kingdom == "Eukaryota" | kingdom == "NA")  & class == "Bigyra" ~ "Chromista",
                               (is.na(kingdom) | kingdom == "Eukaryota" | kingdom == "NA")  & class == "Cryptophyceae" ~ "Chromista",
                               (is.na(kingdom) | kingdom == "Eukaryota" | kingdom == "NA")  & class == "Phaeosacciophyceae" ~ "Chromista",
                               (is.na(kingdom) | kingdom == "Eukaryota" | kingdom == "NA")  & class == "Glaucocystophyceae" ~ "Chromista",
                               (is.na(kingdom) | kingdom == "Eukaryota" | kingdom == "NA")  & order == "Jakobida" ~ "Protozoa",
                               (is.na(kingdom) | kingdom == "Eukaryota" | kingdom == "NA")  & order == "Malawimonadida" ~ "Protozoa",
                               (is.na(kingdom) | kingdom == "Eukaryota" | kingdom == "NA")  & order == "Pelagomonadales" ~ "Chromista",
                               (is.na(kingdom) | kingdom == "Eukaryota" | kingdom == "NA")  & order == "Pinguiochrysidales" ~ "Chromista",
                               (is.na(kingdom) | kingdom == "Eukaryota" | kingdom == "NA")  & order == "Parmales" ~ "Chromista",
                               (is.na(kingdom) | kingdom == "Eukaryota" | kingdom == "NA")  & order == "Tribonematales" ~ "Chromista",
                               (is.na(kingdom) | kingdom == "Eukaryota" | kingdom == "NA")  & order == "Mischococcales" ~ "Chromista",
                               (is.na(kingdom) | kingdom == "Eukaryota" | kingdom == "NA")  & order == "Botrydiales" ~ "Chromista",
                               (is.na(kingdom) | kingdom == "Eukaryota" | kingdom == "NA")  & family == "Nucleariidae" ~ "Protozoa",
                               (is.na(kingdom) | kingdom == "Eukaryota" | kingdom == "NA")  & order == "Telonemida" ~ "Chromista",
                               (is.na(kingdom) | kingdom == "Eukaryota" | kingdom == "NA")  & order == "Xanthophyceae" ~ "Chromista",
                               (is.na(kingdom) | kingdom == "Eukaryota" | kingdom == "NA")  & class == "Choanoflagellata" ~ "Protozoa",
                               (is.na(kingdom) | kingdom == "Eukaryota" | kingdom == "NA")  & class == "Xanthophyceae" ~ "Chromista",
                               (is.na(kingdom) | kingdom == "Eukaryota" | kingdom == "NA")  & order == "Tsukubamonadida" ~ "Protozoa",
                               (is.na(kingdom) | kingdom == "Eukaryota" | kingdom == "NA")  & phylum == "Picozoa" ~ "Plantae", # this one was very hard to discern based on my search
                               # keep current kingdom if we cannot assign it (may be Eukaryota is from NCBI data) and improve function over time
                               T ~ kingdom))
  # return final dataframe with the additional kingdom colum
  return(mydf_ed)
}

getTaxTable <- function(database_tax, database_name){
  # Creates summary table for reference database stats
  #
  # Args:
  #   dataframe including columns with higher taxonomic (kingdom, phylum, class, order, family, genus, species)
  # Returns:
  #   The same dataframe with an extra column for kingdom
  #
  taxtable <- database_tax %>%
    group_by(kingdom, phylum) %>% 
    mutate(database = database_name,
           n_seqs = n(),
           uniq_class = n_distinct(class, na.rm = T),
           uniq_order = n_distinct(order, na.rm = T),
           uniq_family = n_distinct(family, na.rm = T),
           uniq_genus = n_distinct(genus, na.rm = T),
           uniq_species = n_distinct(species, na.rm = T)) %>% 
    filter(phylum != "phylum") %>% 
    distinct(database, kingdom, phylum, n_seqs, uniq_class, uniq_order, uniq_family, uniq_genus, uniq_species) %>% 
    arrange(kingdom, phylum) %>% 
    relocate(database, .before = "phylum")
  return(taxtable)
}

# Count number of ambiguities (based on IUPAC code)
countAmbiguities <- function(x){sum(str_count(str_to_upper(x), c("R", "Y", "W", "S", "M", "K", "H", "B", "D", "V", "X", "N")))}

addSequenceInfo <- function(mydf, myfasta = midori){
  # Adds information about the sequences based on fasta fileCleans 
  # 
  # Args:
  # mydf: MIDORI dataframe from function parseMidoriFastaNames
  # myfasta: fasta file in the environment
  #
  # what is the range of sequence lengths?
  seqlen_midori <- map_int(myfasta, nchar)
  # what is the number of ambiguities
  ambig_midori <- map_int(myfasta, countAmbiguities)
  # add sequence info to dataframe
  mydf_ed <- mydf %>%
    mutate(seq_len = seqlen_midori,
           n_ambig = ambig_midori,
           p_ambig = (n_ambig * 100)/seq_len) 
  # remove objects not in use
  rm(seqlen_midori, ambig_midori)
  # return edited dataframe
  return(mydf_ed)
}