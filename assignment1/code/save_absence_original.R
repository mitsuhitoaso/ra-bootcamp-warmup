# Read all Excel files in the raw data folder
# Read 生徒数 (number of students) data
df_ns <- read_xlsx("../../事前課題/data/raw/生徒数/生徒数.xlsx")

# Read 不登校生徒数 (school refusal) data as a list
df_sr_list <- 
  list.files("../../事前課題/data/raw/不登校生徒数",
             pattern = "\\.xlsx$",
             full.names = TRUE) %>%
  set_names(~ str_remove(basename(.), "\\.xlsx$")) %>%  # assign names
  map(read_xlsx)

# Rename columns in the number of student data
df_ns <- df_ns %>% 
  rename(
    pref = 都道府県,
    year = 年度,
    n = 生徒数
  )

# Rename columns in the school refusal data
df_sr_list <- df_sr_list %>%
  map( ~ .x %>% 
         rename(
           pref = 都道府県,
           n_sr = 不登校生徒数
         )
  )

# Rename the list elements not to include Japanese
df_sr_list <- df_sr_list %>%
  set_names(~ str_c("df_sr_", str_extract(., "^\\d{4}")))

# Save the data frames
# Save 生徒数 (number of students) data
df_ns %>%
  saveRDS(file = "../../事前課題/data/original/df_ns.rds")

# Save 不登校生徒数 (school refusal) data
df_sr_list %>%
  imap(~ {
    # build filename using the list element name
    file_name <- file.path("../../事前課題/data/original", paste0(.y, ".rds"))
    saveRDS(.x, file_name)
  })
