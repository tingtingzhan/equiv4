
#' @import methods
#' @import cli


#' @title \linkS4class{equiv}
#' 
#' @description
#' An `S4` object to determine the equivalence(s) at a margin.
#' 
#' @slot caption \link[base]{character} scalar
#' 
#' @slot .Data \link[base]{numeric} \link[base]{vector}, \eqn{x} without missing value
#' 
#' @slot names \link[base]{names} of the slot `@.Data`
#' 
#' @slot target (optional) \link[base]{numeric} \link[base]{vector} \eqn{x_0}
#' 
#' @slot tol \link[base]{numeric} scalar, the tolerance, default value is `.Machine$double.eps`
#' 
#' @references 
#' \url{https://en.wikipedia.org/wiki/Bioequivalence}
#' 
#' @note
#' 
#' The parameter/slot `'caption'` is named after the function \link[flextable]{set_caption}. Another option is to use `title` as in the function \link[ggplot2]{labs}.
#' 
#' The parameter/slot (`'current'` and) `'target'` are named after the function \link[base]{all.equal.numeric}.
#' 
#' @examples 
#' x = c(a=2e-3, b=2e-2, c=2e-1, d=2, e=2e1)
#' targt = rnorm(n = length(x), mean = x, sd = x/10)
#' names(targt) = names(x)
#' x |> equiv()
#' x |> equiv(target = targt)
#' @keywords equivalence target tolerance
#' @export
setClass(Class = 'equiv', contains = 'numeric', slots = c(
  caption = 'character',
  names = 'character',
  target = 'numeric',
  tol = 'numeric'
), prototype = prototype(
  tol = .Machine$double.eps
))









#' @rdname equiv-class
#' @param x \link[base]{numeric} \link[base]{vector}, to be converted to the slots `@.Data` and `@names`
#' @param caption,target,tol see **Slots**
#' @param ... additional parameters, currently of no use
#' @export
equiv <- \(
  x, 
  target = double(),
  caption = character(),
  tol = .Machine$double.eps,
  ...
) {
  
  if (length(caption) > 1L) stop('`caption` length must <=1L')
  
  if (missing(x)) return(new(Class = 'equiv'))
  
  if (any(id <- is.na(x))) x <- x[!id]
  
  if (all(is.infinite(x))) return(new(Class = 'equiv')) # divided by a total of 0
  
  if (any(is.infinite(x))) stop('does not allow Inf in `x`')
  
  if ((length(tol) != 1L) || is.na(tol)) stop('`tol` must be scalar')
  if (any(id <- (abs(x) < tol))) x <- x[!id]
  
  if (any(id <- (x < 0))) x <- x[!id] # exception handling
  
  nx <- length(x)
  if (!nx) return(new(Class = 'equiv'))
  
  nmx <- names(x)
  if (!length(nmx) || anyNA(nmx) || !all(nzchar(nmx))) {
    stop('`x` must be fully named')
  } 
  
  if (!length(target)) return(new(
    Class = 'equiv', 
    x,
    caption = caption
  ))
  
  nmt <- names(target)
  if (!length(nmt) || anyNA(nmt) || !all(nzchar(nmt))) stop('@target must be fully named')
  
  if (!identical(nmt, nmx)) {
    z <- x * NA_real_
    nm <- intersect(nmx, nmt)
    z[nm] <- target[nm]
    target <- z
  }
  
  if (any(id <- (abs(x - 1) < .Machine$double.eps) & is.na(target))) {
    x <- x[!id]
    target <- target[!id]
  }
  
  return(new(
    Class = 'equiv', 
    x, 
    caption = caption, 
    target = target,
    tol = tol
  ))
  
}






