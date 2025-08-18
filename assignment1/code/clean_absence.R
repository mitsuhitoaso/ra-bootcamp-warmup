# Load the saved RDS files
df_ns <- readRDS("../../事前課題/data/original/df_ns.rds")
df_sr_list <- 
  list.files("../../事前課題/data/original/",
             pattern = "^df_sr_\\d{4}\\.rds$",
             full.names = TRUE) %>%
  set_names(~ str_remove(basename(.), "\\.rds$")) %>%
  map(readRDS)

# Convert class of variables in each data
# Number of students data
df_ns <- df_ns %>% 
  mutate(year = as.integer(year)) # convert 年度 to integer

# School refusal data
df_sr_list <- df_sr_list %>%
  # apply a function to each data frame in the list
  imap( ~ { # create a function with two arguments (.x and .y) 
    # second argument (.y)
    year_val <- str_extract(.y, "\\d{4}")  # extract year from name
    # first argument (.x)
    .x %>%
      # convert class of columns
      mutate(
        n_sr = as.numeric(n_sr),
        year = as.integer(year_val),
        blank = NULL # remove blank column
      )
  }) # close function and `imap()`

# Combine the data frames in the list into one data frame
df_sr <- df_sr_list %>% 
  bind_rows()

# Merge the number of students data with the school refusal data
df <- df_ns %>% 
  left_join(df_sr, join_by(pref, year)) %>% 
  # Calculate the school refusal rate
  mutate(sr_rate = n_sr / n)

# Save the data frame
df %>%
  saveRDS(file = "../../事前課題/data/cleaned/df.rds")
