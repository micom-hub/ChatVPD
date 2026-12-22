# File to explore the measles data structure
library(tidyverse)
dropbox_path <- "/Users/cameron/Library/CloudStorage/Dropbox-UniversityofMichigan/SPH-MICOM/PROJECTS/MISUPPORT/to_be_named_ollama_thing/20261217_measles_investigations.csv"
measles_headings <- names(read_csv(dropbox_path, n_max = 0, col_names = T) )
