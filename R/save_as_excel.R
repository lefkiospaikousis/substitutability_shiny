#' Export to EXCEL
#' This functions saves the analysis table as an excel Workbook
#'
#' @param data The analysis table
#' @param filename String. The filename of the Workbook
#' @param vars_pct String. vector of colnames to be formatted as Percentages
#'
#' @return An excel workbook with 1 sheet  named 'data'
#' @export
#'
#' @examples
save_as_excel <- function(data, dictionary, filename, vars_pct, vars_rnd2, vars_rnd3){
  
  
  wb <- openxlsx::createWorkbook(
    creator = "RetailZoom",
    
    title = "Adjusted quantities"
  )
  
  openxlsx::addWorksheet(wb, sheetName = "data")
  openxlsx::addWorksheet(wb, sheetName = "dictionary")
  
  style_pct <- openxlsx::createStyle(numFmt = "PERCENTAGE")
  style_round_2 <- openxlsx::createStyle(numFmt = "0.00")
  style_round_3 <- openxlsx::createStyle(numFmt = "0.000")
  
  
  dt_rows <- nrow(data)
  
  openxlsx::writeData(wb, "data",data)
  openxlsx::writeData(wb, "dictionary",dictionary)
  
  # need the indices of the columns to format
  col_ind_pct    <-match(vars_pct, names(data))
  col_ind_round2 <-match(vars_rnd2, names(data))
  col_ind_round3 <-match(vars_rnd3, names(data))
  
  
  openxlsx::addStyle(wb, 
                     sheet = "data", 
                     style = style_pct,
                     rows = 2:(dt_rows+1), 
                     cols = col_ind_pct,  
                     gridExpand = TRUE
  )
  
  openxlsx::addStyle(wb, 
                     sheet = "data", 
                     style = style_round_2,
                     rows = 2:(dt_rows+1), 
                     cols = col_ind_round2,  
                     gridExpand = TRUE
  )
  
  openxlsx::addStyle(wb, 
                     sheet = "data", 
                     style = style_round_3,
                     rows = 2:(dt_rows+1), 
                     cols = col_ind_round3,  
                     gridExpand = TRUE
  )
  
  openxlsx::saveWorkbook(wb, file = filename, overwrite = TRUE)
  
  
}
