

# As shown on the table
names_in_order <- c("Category",
  "Group level",
  "Listing status",
  "Status",
  "Action",
  "Product ID",
  "Product Name",
  "PrimarySub (code)",
  "PrimarySub (name)",
  "SecondarySub (code)",
  "SecondarySub (name)",
  "#Substitute for",
  "% Within",
  "Penetration",
  "Distinct stores",
  "Distinct stores (suggested)",
  "Planogram Quantity",
  "Planogram Quantity Adj",
  "Planogram Sales",
  "Planogram Sales Adj",
  "Price uom",
  "Weighted price",
  "Price segment",
  "Wt1",
  "Facings chain",
  "Facings",
  "RFM_555 Chain",
  "RFM_555",
  "Chain sales",
  "Chain sales Adj",
  "Lost sales Adj",
  "Gained sales Adj",
  "Lost quantity Adj",
  "Gained quantity Adj",
  #"New Quantity",
  #"New Sales",
  #"New sales adj",
  #"New Adj Quantity",
  "Expected demand",
  "Expected Adj demand",
  "Centimeters",
  "Qty per MonthStoreCent",
  "Sales per MonthStoreCent",
  "Planogram share",
  "Chain share",
  "New share",
  "Active months",
  "Weighted Ratio",
  "First date",
  "Last date",
  "Promo sales",
  "Expected sales",
  "Expected Adj Sales")



#' The column order
#'                 
#' @param col_order String vector of column names as shown in the Analysis Table
#' @param dict_col_names String. The vector f dictionary column names calculated in the app
get_the_col_order <- function(names_in_order, dict_col_names){
  
  # reverse the name-value of the dictionary vector
  dict_names <- setNames(names(dict_col_names), dict_col_names)
  
  if(!setequal(dict_names, names_in_order)){
    stop(glue::glue(
    "-Something is wrong in the Dictionary-
      Some values in 'col_name' in the dictionary, are not in the
      list of desired column order")
    )
  }
  
  # The column order
  names(dict_names[order(match(dict_names, names_in_order))])
  
}





