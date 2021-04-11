#' Recreates the Analysis table after the user clicks on the table for Listing-Delisting
#' TODO Document it
recreate_analysis_table <- function(initial_data,
                                    adjusted_quantities,
                                    vars_update,
                                    column_order,
                                    store_level
                                    ){

  #browser()
  if(!all(vars_update %in% names(initial_data))){
    stop(glue::glue(
      "Not all vars_update in the initial table!
       Check out: {paste(setdiff(vars_update, names(initial_data)), collapse = ',')}"
      )
    )
  }
  
  temp <- 
    initial_data %>%
    
    # drop old columns
    select(-all_of(vars_update)) %>%
    left_join(
      adjusted_quantities 
      ,by = c("Productid" = "Cross")
    ) %>%
    # re arrnge to match the intial table
    select(all_of(column_order))

  # Alter the Action column according to User requirements
  # depending on the level (Chain, Planogram/ Store)
  if(store_level == "Chain"){
    newDt <- temp %>%
      mutate(
        # in the chain, the Listing sttus is always YES
        Action = if_else(Listing_status ==  "Yes" & Action == "In", "", "delist")
      )
  } else {
    newDt <- temp %>% 
      mutate(
        Action   = case_when(
          # Do nothing if 
          Listing_status == "No" & Action ==  "Out" ~ "",
          Listing_status == "Yes" & Action ==  "In" ~ "",
          # Change accordingly
          Listing_status == "Yes" & Action == "Out" ~ "delist",
          Listing_status == "No" & Action == "In" ~ "list",
          TRUE ~ "missed it" #  hopefully i haven;t missed something :)
        )
      )
  }
  
  newDt
}
