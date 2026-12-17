
expect_equal(
  object = equiv(), 
  expected = new(Class = 'equiv')
)

expect_equal(object = {
  (c(a = .6, b = 1.3) / 0) |>
    equiv()
}, expected = new(Class = 'equiv'))


expect_no_error(object = {
  c(a = .6, b = 1.3) |>
    equiv() |>
    print()
})


expect_no_error(object = {
  c(a = .6, b = 1.3) |>
    equiv(caption = 'Title') |>
    print()
})

expect_no_error(object = {
  c(a = .6, b = 1, c = 1.3) |>
    equiv(target = c(c = 1)) |>
    print()
})
  
expect_no_error(object = {  
  c(a = .6, b = 1.3, d = .9) |>
    equiv(target = c(b = 1, e = 1)) |>
    print()
})


