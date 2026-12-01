



#' @export
names.equiv <- \(x) {
  x@current |> 
    names()
}


#' @export
`names<-.equiv` <- \(x, value) {
  names(x@current) <- value
  return(x)
}


