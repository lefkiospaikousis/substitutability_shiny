# Validate the data the RZSUb shiny app needs


#' Validate the product facts
#' @param data The `product_facts` file
validate_product_facts <- function(data){
  
  source(here::here("R/column_specifications.R"), local = TRUE)
  columns <- names(col_specs_facts$cols)
  missingOptions <- setdiff(columns, names(data))
  
  if( length(missingOptions)>0){
    stop(paste('Columns:',
               paste(missingOptions, collapse = ','),
               'is/are missing from ' ,
               deparse(substitute(data)) ), call. = FALSE
    )
  } else {
    print("'Products facts' names GOOD!")
    return(invisible(NULL))
  }
   
  
}

#' Validate the Segments data
#' @param data The `segments` file
validate_segments <- function(data){

  source(here::here("R/column_specifications.R"), local = TRUE)
  columns <- names(col_specs_segments$cols)
  missingOptions <- setdiff(columns, names(data))
  
  if( length(missingOptions)>0){
    stop(paste('Columns:',
               paste(missingOptions, collapse = ','),
               'is/are missing from ' ,
               deparse(substitute(data)) ), call. = FALSE
    )
  }else {
    print("'Segments' names GOOD!")
    return(invisible(NULL))
  }
  
  
}