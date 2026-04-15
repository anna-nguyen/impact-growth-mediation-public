################################################################################
# @Description - This file generates a data dictionary from all .dta data files,
#   extracting variable names, labels, types, and value labels.
# @Inputs - 0-config.R (sources configuration and file paths)
#   - .dta files in box_data_folder (all Stata data files)
#   - dpsp_delivery_data_filepath (DPSP delivery database .dta)
# @Outputs - IMPACT_data_dictionary.csv (combined data dictionary for all files)
################################################################################
source(here::here("0-config.R"))
data_files = list.files(box_data_folder)
data_files = data_files[str_detect(data_files, ".dta")]

extract_val_labels = function(df_values) {
  if (is.null(df_values)) {
    return(NULL)
  } else {
    return(
      df_values %>%
        as.data.frame() %>%
        rownames_to_column("value_label") %>%
        rename("value" = ".") %>%
        mutate(label = glue("{value} ({value_label})")) %>%
        pull(label) %>%
        paste0(collapse = ", ")
    )
  }
}

create_data_dictionary = function(file_name) {
  df = read_dta(paste0(box_data_folder, file_name))
  
  value_labels = 
    sapply(val_labels(df), extract_val_labels) %>% 
    unlist() %>% 
    as.data.frame() %>% 
    rownames_to_column("var_name") %>% 
    rename("var_values" = ".") 
  
  df_labels = df %>% 
    var_label() %>%
    lapply(function(x) ifelse(is.null(x), NA, x)) %>% 
    unlist() %>% 
    as.data.frame() %>% 
    rownames_to_column("var_name") %>% 
    rename("var_label" = ".") %>% 
    mutate(file_name = file_name, 
           data_type = sapply(df, class) %>% as.character()) %>% 
    left_join(value_labels, by = "var_name") %>% 
    select(file_name, everything())
  
  return(df_labels)
}

data_dictionary = 
  lapply(data_files, create_data_dictionary) %>% 
  bind_rows()


dpsp_delivery_data = read_dta(dpsp_delivery_data_filepath)
delivery_value_labels = 
  sapply(val_labels(dpsp_delivery_data), extract_val_labels) %>% 
  unlist() %>% 
  as.data.frame() %>% 
  rownames_to_column("var_name") %>% 
  rename("var_values" = ".") 

delivery_labels = dpsp_delivery_data %>% 
  var_label() %>%
  lapply(function(x) ifelse(is.null(x), NA, x)) %>% 
  unlist() %>% 
  as.data.frame() %>% 
  rownames_to_column("var_name") %>% 
  rename("var_label" = ".") %>% 
  mutate(file_name = "DPSP delivery database_FINAL.dta", 
         data_type = sapply(dpsp_delivery_data, class) %>% as.character()) %>% 
  left_join(delivery_value_labels, by = "var_name") %>% 
  select(file_name, everything())


write_csv(data_dictionary %>% bind_rows(delivery_labels), here::here("IMPACT_data_dictionary.csv"))



