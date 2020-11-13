#' Checks if the supplied datasets have common categories
#' @param ... The datasets. Usually the 'product_facts' 'segments' and 'subRatio' but also others if you want
#' @importFrom dplyr lst select mutate distinct pull rowwise
#' @importFrom tibble enframe
#' @importFrom purrr reduce map map_lgl
#' @importFrom magrittr %>%
check_data_files <- function(...){
  
  datasets <- dplyr::lst(...)
  
  '%>%' <- magrittr::`%>%`
  
  # TODO Checks that each file has its fields
  # TODO Writeup the functions?
  # validate_product_facts()
  # validate_segments()
  # validate_subRatio()
  
  # Do all datasets have the 'Category' col inside
  have_category <- 
    purrr::map_lgl(datasets, ~{
      
      "Category" %in% names(.)
    }
    )
  
  if(!all(have_category)){
    
    usethis::ui_oops("Not all datasets  have ta column named 'Category'. Check below")
    print(have_category)
    stop("Check the created datasets and run the function again", call. = FALSE)
  }
  
  
  all_cats <- 
    datasets %>% 
    purrr::map(~dplyr::distinct(., Category) %>% dplyr::pull()) %>% 
    purrr::reduce(union)
  
  tbl <- 
    datasets %>% 
    tibble::enframe("Dataset", "data") %>% 
    dplyr::rowwise() %>% 
    dplyr::mutate(Categories = list(dplyr::distinct(data, Category) %>% dplyr::pull())) %>% 
    dplyr::mutate(n_cats  = length(Categories),
           missing =  setdiff(all_cats,Categories) %>% paste(collapse = ",")
           
    ) 
  
  common_cats <- purrr::reduce(tbl$Categories, intersect)
  all_good <- length(all_cats) == length(common_cats)
  
  
  cat("**************************************************************************************\n")
  cat(glue::glue("There are {length(all_cats)} unique categories in the {length(datasets)} datasets combined"))
  cat("\n")
  
  if(all_good){
    usethis::ui_done("ALL GOOD! See below")
  } else {
    usethis::ui_oops("Not all good! See below")
  }
  
  print(
    tbl %>% 
      dplyr::select(
        Dataset, n_cats, "Missing Categs"= missing
      ) %>% 
      knitr::kable()
  )
  
  cat("\n")
  cat("**************************************************************************************\n")
  
}









