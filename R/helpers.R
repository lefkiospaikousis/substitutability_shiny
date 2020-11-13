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