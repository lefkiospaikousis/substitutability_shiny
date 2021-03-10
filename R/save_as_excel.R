#' Export to EXCEL
#' This functions saves the analysis table as an excel Workbook
#'
#' @param data The analysis table
#' @param filename String. The filename of the Workbook
#' @param vars_pct String. vector of colnames to be formatted as Percentages
#' @param vars_rnd0 String. Vector of colnames to be rounded to 0 d.p.
#' @param vars_rnd2 String. Vector of colnames to be rounded to 2 d.p.
#' @param vars_rnd3 String. Vector of colnames to be rounded to 3 d.p.
#' @param dict_col_names String.Named Vector of the dictionary column names and short names
#'
#' @return An excel workbook with 1 sheet  named 'data'
#' @export
#'
#' @examples
save_as_excel <- function(data, 
                          dictionary, 
                          filename, 
                          vars_pct, vars_rnd0, vars_rnd2, vars_rnd3, 
                          dict_col_names){
  
  #browser()
  wb <- openxlsx::createWorkbook(
    creator = "RetailZoom",
    
    title = "Adjusted quantities"
  )
  data <- 
  data %>% 
    select(any_of(dict_col_names))
  
  openxlsx::addWorksheet(wb, sheetName = "data")
  openxlsx::addWorksheet(wb, sheetName = "dictionary")
  
  style_pct <- openxlsx::createStyle(numFmt = "PERCENTAGE")
  style_round_0 <- openxlsx::createStyle(numFmt = "0")
  style_round_2 <- openxlsx::createStyle(numFmt = "0.00")
  style_round_3 <- openxlsx::createStyle(numFmt = "0.000")
  
  
  dt_rows <- nrow(data)
  
  openxlsx::writeData(wb, "data",data)
  openxlsx::writeData(wb, "dictionary",dictionary)
  
  # need the indices of the columns to format
  #col_ind_pct    <-match(vars_pct, names(data))
  #col_ind_round2 <-match(vars_rnd2, names(data))
  #col_ind_round3 <-match(vars_rnd3, names(data))
  
  # Now I have pretty names in the column names.Need to usse the dictionary
  col_ind_pct    <- match(names(dict_col_names[dict_col_names %in% vars_pct]), names(data))
  col_ind_round0 <-match(names(dict_col_names[dict_col_names %in% vars_rnd0]), names(data))
  col_ind_round2 <-match(names(dict_col_names[dict_col_names %in% vars_rnd2]), names(data))
  col_ind_round3 <-match(names(dict_col_names[dict_col_names %in% vars_rnd3]), names(data))
  
  
  openxlsx::addStyle(wb, 
                     sheet = "data", 
                     style = style_pct,
                     rows = 2:(dt_rows+1), 
                     cols = col_ind_pct,  
                     gridExpand = TRUE
  )
  
  openxlsx::addStyle(wb, 
                     sheet = "data", 
                     style = style_round_0,
                     rows = 2:(dt_rows+1), 
                     cols = col_ind_round0,  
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
