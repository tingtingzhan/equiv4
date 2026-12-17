
#' @export
format.equiv <- \(x, accuracy = .1, ...) {
  
  n <- length(x)
  if (!n) return(invisible()) # exception handling
  
  # [binlabel] by column!!!
  
  fn <- \(..., accuracy) {
    min(..., na.rm = TRUE) |>
      binlabel(accuracy = accuracy)
  }
  
  z <- array('-', dim = c(2L, n), dimnames = list(
    c('Current', 'Target'), 
    names(x)
  ))
  
  fn_label <- if (length(x@target)) {
    mapply(FUN = fn, x, x@target, accuracy = accuracy, SIMPLIFY = FALSE)
  } else {
    mapply(FUN = fn, x, accuracy = accuracy, SIMPLIFY = FALSE)
  }
  
  fmt_x <- mapply(
    FUN = \(fn, x) fn(x), 
    fn = fn_label, x = x, 
    SIMPLIFY = TRUE
  )
  
  if (length(x@target)) {
    
    z[1L, ] <- fmt_x |>
      mapply(FUN = \(x, rel) {
        switch(
          EXPR = rel, 
          '1' = { # x < target
            x |> col_br_blue() |> style_bold()
          }, 
          'NA' =, '2' = { # x == target
            x |> col_grey()
          }, 
          '3' = { # x > target
            x |> col_br_red() |> style_bold()
          }
        )
      }, 
      x = _, 
      rel = x |>
        cut.equiv(...) |>
        as.character()
      )
    
    z[2L, ] <- mapply(
      FUN = \(fn, x) fn(x), 
      fn = fn_label, x = x@target, 
      SIMPLIFY = TRUE
    )
    
  } else {
    
    z[1L, ] <- fmt_x
    
  }
  
  return(z)
  
}

