# Load the saved RDS files
df_nc_list <- 
  list.files("../../事前課題/data/original/",
             pattern = "^classroom_\\d{4}\\.rds$",
             full.names = TRUE) %>%
  set_names(~ str_remove(basename(.), "\\.rds$")) %>%
  map(readRDS)

# --- 0) helper: Japanese era -> Gregorian year --------------------------------
era_to_year <- function(x) {
  # x like "平成25年度……", "令和4年度", etc.
  if (str_detect(x, "令和\\d+")) {
    as.integer(str_extract(x, "(?<=令和)\\d+")) + 2018   # Reiwa 1 = 2019
  } else if (str_detect(x, "平成\\d+")) {
    as.integer(str_extract(x, "(?<=平成)\\d+")) + 1988   # Heisei 1 = 1989
  } else {
    NA_integer_
  }
}

# --- 1) get the year from cell [1,1] in each df, convert to seireki -----------
years <- map_int(df_nc_list, ~ era_to_year(.x[[1, 1]]))

# rename list elements to classroom_YYYY
df_nc_list <- set_names(df_nc_list, paste0("classroom_", years))

# --- 2) clean each df ----------------------------------------------------------
clean_one <- function(dat) {
  # (a) use first row as header, after removing "学級"
  header <- dat %>% slice(1) %>% as.character()
  header <- header %>% str_replace_all("学級", "") %>% 
    str_squish() %>%                    # collapse multiple spaces
    str_replace_all(" ", "") %>%        # remove any remaining spaces
    str_replace_all("～", "-") %>%      # replace Japanese tilde with ASCII hyphen
    str_replace_all("以上", "plus") %>% # replace "以上" with "plus"
    if_else(str_detect(., "^[0-9]"), 
            paste0("class_", .), .)     # prefix numeric-like names with "class_"
  
  # ensure 1st col is named "pref"
  header[1] <- "pref"
  names(dat) <- header
  
  # drop the header row
  dat <- dat %>% slice(-1)
  
  # (b) remove the 「計」 column if present
  dat <- dat %>% select(-計)
  
  # (c) coerce numeric-like columns (leave 'pref' as character)
  dat <- dat %>%
    mutate(across(-pref, ~ suppressWarnings(readr::parse_number(as.character(.x)))))
  
  dat
}

df_nc_list_clean <- map(df_nc_list, clean_one)

# --- 3) add prefecture code (1..47 in order), add year, and bind --------------
df_nc_stacked <-
  imap_dfr(df_nc_list_clean, ~ {
    year_val <- as.integer(str_extract(.y, "\\d{4}$"))
    .x %>%
      mutate(
        pref_code = row_number(),  # 1..47 top to bottom
        year = year_val
      )
  })

# --- 4) order by prefecture code and year -------------------------------------
df_nc_stacked <- df_nc_stacked %>% 
  arrange(pref_code, year) %>% 
  relocate(pref_code, pref, year)

# --- 5) convert to long format -------------------------------------------------
# keep pref / pref_code / year; pivot all numeric-named columns (e.g., "0","1",...,"20")
df_nc_long <- df_nc_stacked %>%
  pivot_longer(
    cols = starts_with("class_"),
    names_to = "class_size",
    values_to = "n_class",
    values_drop_na = TRUE
  ) %>%
  # Parse class_size like: class_0, class_43-48, class_61plus
  mutate(
    size_raw = str_remove(class_size, "^class_"),
    is_plus  = str_detect(size_raw, "plus$"),
    lower    = parse_number(size_raw),
    upper    = case_when(
      is_plus ~ Inf,                                        # "61plus" -> Inf
      str_detect(size_raw, "-") ~ 
        as.integer(str_extract(size_raw, "(?<=-)[0-9]+")),  # "43-48" -> 48
      TRUE ~ lower                                          # "0" -> 0
    )
  )

# --- 6) calculate class size and clean up temporary columns -------------------
df_nc_long <- df_nc_long %>%
  # Add a new column for class size (average of lower and upper bounds)
  mutate(class_size = ifelse(size_raw == "61plus", 61, (lower + upper) / 2)) %>%
  # Remove the temporary columns
  select(-size_raw, -is_plus, -lower, -upper)

# --- 7) calculate total number of classes per prefecture and year -------------
df_nc_long <- df_nc_long %>%
  group_by(pref_code, pref, year) %>%
  mutate(
    n_school = sum(n_class, na.rm = TRUE),   # total schools per prefecture/year
    n_class_x_school = class_size * n_class  # class size × count of schools at that size
  ) %>%
  ungroup()

# --- 8) final summarization ---------------------------------------------------
# calculate total number of classes per prefecture and year
df_nc <- df_nc_long %>% 
  group_by(pref_code, pref, year) %>%
  summarise(
    total_class_num = sum(n_class_x_school, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  # arrange by prefecture code and year
  arrange(pref_code, year)

# Save the cleaned data
df_nc %>%
  saveRDS(file = "../../事前課題/data/cleaned/df_nc.rds")
