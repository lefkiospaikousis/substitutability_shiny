# Helper functions

#' Format as euro
euro <- scales::dollar_format(
  prefix = "\u20ac", # the euro symbol
  suffix = "",
  big.mark = ",",
  decimal.mark = ".",
  accuracy = 1
)


# wrapper function around ValueBox to change the font size
valueBox2 <- function(value, subtitle, icon = NULL, color,...){
  
  
  shinydashboard::valueBox(
    
    value  = p(value, style= "font-size: 16px;"),
    subtitle = subtitle,
    icon = icon,
    color = color,
    ... # other args passed to valueBox
    
  )
  
}


# A new value box

valueBox_thin <- function(value, subtitle, icon = NULL, color = "aqua", width = NULL,
                          href = NULL){
  
  
  shinydashboard:::validateColor(color)
  if (!is.null(icon)) 
    shinydashboard:::tagAssert(icon, type = "i")
  boxContent <- div(class = paste0("small-box bg-", color), 
                    div(class = "inner", div(value, style= "font-size: 16px;  font-weight: bold;"), subtitle), if (!is.null(icon)) 
                      div(class = "icon-large", icon))
  if (!is.null(href)) 
    boxContent <- a(href = href, boxContent)
  div(class = if (!is.null(width)) 
    paste0("col-sm-", width), boxContent)
  
  
}


#' Gets the column names from the Dictionary.
#' if all names in `analysis_table` are found in the dictionary, ok
#' If not, then the app fails gracefully :)
#' 
get_dictionary_names <- function(dict_names, var_names){
  #browser()
  col_names <- purrr::keep(.x = dict_names, .p = ~ .x %in% var_names) 
  
  #setdiff(var_names, dict_names)
  
  if(length(col_names) == length(var_names)){
    return(col_names) 
  } else {
    validate("There is a problem in the variable names.\n.Check the  database column names or contact the app author and supply the error code #C4356")
  }
  
}


#' Gets the column names from the Dictionary.
#' if all names in `analysis_table` are found in the dictionary, ok
#' If not, then the app fails gracefully :)
#' 
get_dictionary_description <- function(dict_names, var_names){
  
  col_names <- purrr::keep(.x = dict_names, .p = ~ .x %in% var_names) 
  
  if(length(col_names) == length(var_names)){
    return(col_names) 
  } else {
    validate("There is a problem in the Dictionary names.\n.Check the  database column names or contact the app author and supply the error code #C4356")
  }
  
}
