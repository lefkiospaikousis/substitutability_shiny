#' Recreates the Analysis table after the user clicks on the table for Listing-Delisting
#' TODO Dosument it
recreate_analysis_table <- function(initial_data,
                                    adjusted_quantities,
                                    vars_update,
                                    column_order,
                                    store_level
                                    ){

  temp <- 
    initial_data %>%
    
    # drop old columns
    select(-all_of(vars_update)) %>%
    left_join(
      adjusted_quantities %>% 
        select(-sales_loss_adj, -sales_gain_adj)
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


# func_data <- readxl::read_xlsx("temp1.xlsx")
# 
# shiny_data <- readxl::read_xlsx("In_Outs-Category_3631-Store_Iki (12).xlsx")
# 
# 
# all.equal(func_data, shiny_data)
# 
# arsenal::comparedf(func_data, shiny_data)
# 
