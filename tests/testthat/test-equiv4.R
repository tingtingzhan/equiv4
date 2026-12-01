
expect_no_error(object = {
  equiv()
  equiv(current = c(a = .6, b = 1.3) / 0)
  equiv(current = c(a = .6, b = 1.3))
  equiv(caption = 'Title', current = c(a = .6, b = 1.3))
  equiv(current = c(a = .6, b = 1, c = 1.3), target = c(c = 1))
  equiv(current = c(a = .6, b = 1.3, d = .9), target = c(b = 1, e = 1))
})


