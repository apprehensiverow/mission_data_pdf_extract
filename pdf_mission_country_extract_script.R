# load required packages

library(tidyverse)
library(pdftools)
library(countries)

# path to pdf file

pdf_path <- "path to the pdf file"

# read in pdf

pdf_raw <- pdf_text(pdf_path)

# extract relevant data

data_extract <- pdf_raw %>%
  str_split("\\n") %>%                                                  # split into rows
  unlist() %>%
  as.data.frame() %>%                                                   # convert to dataframe
  rename_all(~paste("data")) %>%                                        # rename for convenience
  mutate(mission = case_when(str_detect(data,"MONUSCO") ~ "MONUSCO",    # label rows that contain the project we want
                             str_detect(data,"MINUSCA") ~ "MINUSCA",
                             str_detect(data,"MINUSMA") ~ "MINUSMA",
                             str_detect(data,"UNMISS") ~ "UNMISS",
                             str_detect(data,"UNAMID") ~ "UNAMID")) %>%
  fill(mission,
       .direction = "down") %>%                                          # col is blank despite belonging to a specific mission, we'll fill it 
  filter(!is.na(mission)) %>%                                            # remove blank mission values (the missions not listed above)
  filter(!str_detect(data,"Total")) %>%                                  # don't need the total rows
  filter(data != "") %>%                                                    # don't need blank rows
  mutate(country_extract = str_split_i(trimws(data), pattern = "  ",1)) %>% # we'll extract the name of the country
  mutate(country_extract = case_when(country_extract == "Democratic Republic of the Congo (DRC)" ~ "Democratic Republic of the Congo",
                                     .default = country_extract)) %>% # DRC isn't detected using countries package, we'll change the name
  mutate(is_country = is_country(country_extract)) %>%                # use function to identify country
  mutate(country = if_else(is_country == FALSE,                       # if it doesn't match, we want it to be NA
                           NA,
                           country_extract)) %>%                      # if it does match, we'll populate the col with the country
  fill(country,
       .direction = "down") %>%                                       # fill in blanks because the country isn't listed for each row
  mutate(personell = str_split_i(trimws(data), pattern = "  ",1)) %>% # extract personell type
  filter(personell != str_squish(data)) %>%                           # remove blank spaces
  mutate(male = str_split_i(str_squish(str_remove(data, personell)), pattern = " ",1)) %>% 
  mutate(female = str_split_i(str_squish(str_remove(data, personell)), pattern = " ",2)) %>%
  mutate(total = str_split_i(str_squish(str_remove(data, personell)), pattern = " ",3)) %>%  
  select(mission,
         country,
         personell,
         male,
         female,
         total) # select relevant columns

data_extract
