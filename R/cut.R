

# @param margin \link[base]{numeric} scalar, the acceptance margin \eqn{m} of the ratio \eqn{x/x_0}, default value is 1.1.  In other words, \eqn{x} is considered equivalent to \eqn{x_0}, if \eqn{x/x_0\in (1/m, m)}.
#' @export
cut.equiv <- \(x, margin = 1.1, ...) {
  
  if (!length(x@current) || !length(x@target)) return(invisible()) # exception handling
  
  (x@current/x@target) |> 
    .bincode(
      breaks = c(0, 1/margin, margin, Inf),
      ...
    )
  
}


