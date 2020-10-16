
#' Save the analysis table as an excel Workbook
#'
#' @param data The analysis table
#' @param filename String. The filename of the Workbook
#' @param vars_pct String. vector of colnames to be formatted as Percentages
#'
#' @return An excel workbook with 1 sheet  named 'data'
#' @export
#'
#' @examples
save_as_excel <- function(data, filename, vars_pct){
  
  
  wb <- openxlsx::createWorkbook(
    creator = "RetailZoom",
    
    title = "Adjusted quantities"
  )
  
  openxlsx::addWorksheet(wb, sheetName = "data")
  
  style_pct <- openxlsx::createStyle(numFmt = "PERCENTAGE")
  
  dt_rows <- nrow(data)
  
  openxlsx::writeData(wb, "data",data)
  
  # need the indices of the columns to format as percentage
  col_indices <-match(vars_pct, names(data))
  
  openxlsx::addStyle(wb, 
                     sheet = "data", 
                     style = style_pct,
                     rows = 2:(dt_rows+1), 
                     cols = col_indices,  
                     gridExpand = TRUE
  )
  
  
  openxlsx::saveWorkbook(wb, file = filename, overwrite = TRUE)
  
  
}
