# Load in required packages
library(rmarkdown)
library(tidyverse)

#Determine which scripts should be run
process_data = F #Runs data analysis 
make_report = F #Runs project summary
knit_manuscript = F #Compiles manuscript draft

############################
### Read in the RAW data ###
############################

if(process_data == T){
  initial_data = read.csv(file = "Raw_data/ctmax_data.csv") %>% 
    drop_na(ctmax) %>% 
    select(-order, -genus, "exp_notes" = notes)
  
  ids = read.csv(file = "Raw_data/specimen_ids.csv", dec = ",", sep = ";") %>%  
    janitor::clean_names() %>% select(-x, -x_1) %>% 
    separate_wider_delim(code_order, delim = ",", names = c("specimen", "order")) %>%
    separate_wider_position(specimen, widths = c(data_sheet = 2, tube = 2)) %>%
    mutate(order = str_remove_all(order, "\""), 
           genus = str_trim(genus),
           species = str_trim(species), 
           species = if_else(species == "" & genus != "", "sp.", species),
           author = if_else(author == "", NA, str_trim(author)),
           eggs = if_else(eggs == "", "absent", "present"),
           data_sheet = as.numeric(data_sheet),
           tube = as.numeric(tube)) %>%  
    select(data_sheet:body_length_um, "id_notes" = notes) %>% 
    mutate(data_sheet = if_else(data_sheet == 30, 34, data_sheet)) |> 
    mutate(species = if_else(species == "cf. vulgaris", "vulgaris", species))
  
  cyc_biogeo = read.csv("Raw_data/cylopoid_biogeography.csv") %>% 
    select(genus, species, low_lat, low_lat_elevation, high_lat, high_lat_elevation) %>% 
    mutate(low_lat_elevation = parse_number(low_lat_elevation),
           high_lat_elevation = parse_number(high_lat_elevation), 
           lat_range = high_lat - low_lat, 
           elev_range = abs(high_lat_elevation - low_lat_elevation),
           genus = str_trim(genus),
           species = str_trim(species))
  
  cal_biogeo = read.csv("Raw_data/calanoid_biogeography.csv") %>% 
    select(genus, species, low_lat, low_lat_elevation, high_lat, high_lat_elevation) %>% 
    mutate(lat_range = high_lat - low_lat, 
           elev_range = abs(high_lat_elevation - low_lat_elevation),
           genus = str_trim(genus),
           species = str_trim(species))
  
  biogeography = bind_rows(cal_biogeo, cyc_biogeo)
  
  cal_genomes = readxl::read_excel(path = "Raw_data/calanoid_genome_size.xlsx") %>% 
    janitor::clean_names() |> 
    select(species, "genome_size_pg" = genome_size) |> 
    mutate(order = "calanoid",
           species = str_trim(species))
  
  cyc_genomes = readxl::read_excel(path = "Raw_data/cyclopoid_genome_size.xlsx") %>% 
    janitor::clean_names() |> 
    mutate(species = paste(genus, species)) |> 
    filter(body_part == "legs") |> 
    select(species, "genome_size_pg" = pg) |> 
    mutate(order = "cyclopoid",
           species = str_trim(species))
  
  genome_size = bind_rows(cal_genomes, cyc_genomes)
  
  mean_genome_size = genome_size %>% 
    group_by(species) %>% 
    summarise(mean_gs = mean(genome_size_pg)) %>% 
    separate_wider_delim(species, delim = " ", names = c("genus", "species"))
  
  ctmax_data = left_join(initial_data, ids) %>% 
    left_join(biogeography, by = c("genus", "species")) %>% 
    left_join(mean_genome_size, by = c("genus", "species"))

  mean_ctmax_data = left_join(initial_data, ids) %>% 
    group_by(genus, species) |> 
    summarise(mean_ctmax = mean(ctmax),
              ctmax_n = n(),
              ctmax_sd = sd(ctmax)) |> 
    left_join(biogeography, by = c("genus", "species")) %>% 
    left_join(mean_genome_size, by = c("genus", "species")) |> 
    filter(genus != "")
  
  
  # test_gs = count(mean_genome_size, genus, species) |> 
  #   select(genus, species, g = n)
  # 
  # test_bg = count(biogeography, genus, species) |> 
  #   select(genus, species, b = n)
  # 
  # test_id = count(left_join(initial_data, ids), genus, species) |> 
  #   select(genus, species, i = n)
  # 
  # test_id |> 
  #   full_join(test_bg, by = c("genus", "species")) |> 
  #   left_join(test_gs, by = c("genus", "species"))
  
  
  write.csv(ctmax_data, "Output/Output_data/ctmax_data.csv", row.names = F)
  write.csv(mean_ctmax_data, "Output/Output_data/mean_ctmax_data.csv", row.names = F)
  
  source(file = "Scripts/01_data_processing.R")
}

##################################
### Read in the PROCESSED data ###
##################################

if(make_report == T){
  render(input = "Output/Reports/report.Rmd", #Input the path to your .Rmd file here
         #output_file = "report", #Name your file here if you want it to have a different name; leave off the .html, .md, etc. - it will add the correct one automatically
         output_format = "all")
}

##################################
### Read in the PROCESSED data ###
##################################

if(knit_manuscript == T){
  render(input = "Manuscript/manuscript_name.Rmd", #Input the path to your .Rmd file here
         output_file = paste("dev_draft_", Sys.Date(), sep = ""), #Name your file here; as it is, this line will create reports named with the date
                                                                  #NOTE: Any file with the dev_ prefix in the Drafts directory will be ignored. Remove "dev_" if you want to include draft files in the GitHub repo
         output_dir = "Output/Drafts/", #Set the path to the desired output directory here
         output_format = "all",
         clean = T)
}
