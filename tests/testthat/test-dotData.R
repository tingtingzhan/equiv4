
x = c(a = .6, b = 1.3) 
x |>
  attr(which = 'names')

setClass(
  Class = 'tempcls', 
  contains = 'numeric', 
  slot = c(
    names = 'character', any = 'ANY'
  ))

# inherit directly from an atomic type via `contains`
z = new('tempcls', x)

expect_equal(object = z@names, expected = letters[1:2])
expect_equal(object = names(z), expected = letters[1:2])

expect_null(object = names(z@.Data))

expect_null(object = {
  names(z@.Data) = names(x) # names cannot be assigned
  names(z@.Data)
})

# explicit slot

expect_equal(object = {
  (new('tempcls', any = x)@any) |>
    names()
}, expected = letters[1:2])



