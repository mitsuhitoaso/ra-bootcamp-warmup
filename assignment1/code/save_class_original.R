# Check the distributed data
readRDS("../../事前課題/data/raw/学級数/課題2_完成版データ.rds") %>%
  slice(1:10) %>%
  kbl(caption = "Table 1: Sample Data with NA Handling",
      booktabs = TRUE,
      digits = 3) %>%
  kable_styling(latex_options = c("striped", "hold_position"))

# Read all Excel files in the raw data folder
# Read 学級数 (number of classrooms) data as a list
df_nc_list <- 
  list.files("../../事前課題/data/raw/学級数",
             pattern = "\\.xlsx$",
             full.names = TRUE) %>%
  set_names(~ str_remove(basename(.), "\\.xlsx$")) %>%  # assign names
  map(read_xlsx)

# Rename columns in the school refusal data
df_nc_list <- df_nc_list %>%
  map( ~ .x %>%
         rename(
           pref = ...1,
           nc = ...2
         )
  )

# Rename the list elements to indicate year
df_nc_list <- df_nc_list %>%
  set_names(~ {
    idx <- as.integer(str_extract(., "\\d+"))   # 1..10
    paste0("classroom_", 2012 + idx)            # 2013..2022
  })

# Save the data frames
df_nc_list %>%
  imap(~ {
    # build filename using the list element name
    file_name <- file.path("../../事前課題/data/original", paste0(.y, ".rds"))
    saveRDS(.x, file_name)
  })
