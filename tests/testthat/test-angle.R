library(ggdiagram)
library(testthat)


test_that("add, subtract, multiply, divide, and exponentiate degrees, radians, and turns",
          {
            purrr::map(list(degree, radian, turn), \(.f) {
              expect_equal(S7::prop(.f(0.1), S7::S7_class(.f(0))@name), 0.1)
              expect_equal(.f(0.1) + .f(0.1), .f(0.2))
              expect_equal(.f(0.1) - .f(0.1), .f(0))
              expect_equal(.f(0.1) * 0.1, .f(0.01))
              expect_equal(.f(0.1) / 2, .f(0.05))
              expect_equal(.f(0.1)^2, .f(0.01))
            })
          })

test_that("ob_angle equality", {
  expect_equal(c(degree(90)), c(ob_angle(degree = 90)))
  expect_equal(c(radian(1)), c(ob_angle(radian = 1)))
  expect_equal(c(turn(0.1)), c(ob_angle(turn = 0.1)))
})



test_that("trig functions work with ob_angle", {
  expect_equal(cos(turn(1)), cospi(2))
  expect_equal(sin(turn(0.25)), sinpi(0.5))
  expect_equal(tan(turn(0.5)), tanpi(1))
})

test_that("cardinal point", {
  expect_identical(ob_angle(0.25), ob_angle("north"))
})

test_that("equality with ob_angle", {
  tidyr::crossing(tibble::tibble(
    .f = list(degree, radian, turn, ob_angle),
    ratio = c(360, 2 * pi, 1, 1)
  ),
  .g = list(`>`, `<`, `<=`, `>=`, `==`, `!=`)) |>
    dplyr::mutate(
      t1 = 0.2,
      t2 = 0.3,
      a1 = purrr::map2(.f, t1, \(f, t) f(t)),
      a2 = purrr::map2(.f, t2, \(f, t) f(t)),
      n1 = ratio * t1,
      n2 = ratio * t2,
      ta = purrr::pmap_lgl(list(.g, a1, a2), \(g, aa1, aa2) g(aa1, aa2)),
      tn = purrr::pmap_lgl(list(.g, n1, n2), \(g, aa1, aa2) g(aa1, aa2)),
      test = ta == tn
    ) |>
    dplyr::pull(test) |>
    all() |>
    expect_true()
})

test_that("trig angles", {
  my_turn <- 1 / 8
  purrr::map2(list(degree, radian, turn, ob_angle), c(360, 2 * pi, 1, 1), \(.f, ratio) {
    expect_equal(sin(.f(ratio * my_turn)), sinpi(2 * my_turn))
    expect_equal(cos(.f(ratio * my_turn)), cospi(2 * my_turn))
    expect_equal(tan(.f(ratio * my_turn)), tanpi(2 * my_turn))
  })
})


test_that("negative x: x@positive becomes positive", {
  expect_equal(degree(-90)@positive@degree, degree(270)@degree)
  expect_equal(degree(-90 - 360)@positive@degree, degree(270)@degree)
  expect_equal(degree(-90 - 360 * 2)@positive@degree, degree(270)@degree)
})

test_that("positive x: x@positive stays positive", {
  expect_equal(degree(90)@positive@degree, degree(90)@degree)
  expect_equal(degree(90 + 360)@positive@degree, degree(90)@degree)
  expect_equal(degree(90 + 360 * 2)@positive@degree, degree(90)@degree)
})

test_that("negative x: x@negative stays negative", {
  expect_equal(degree(-90)@negative@degree, degree(-90)@degree)
  expect_equal(degree(-90 - 360)@negative@degree, degree(-90)@degree)
  expect_equal(degree(-90 - 360 * 2)@negative@degree, degree(-90)@degree)
})

test_that("positive x: x@negative becomes negative", {
  expect_equal(degree(90)@negative@degree, degree(-270)@degree)
  expect_equal(degree(90 + 360)@negative@degree, degree(-270)@degree)
  expect_equal(degree(90 + 360 * 2)@negative@degree, degree(-270)@degree)
})


test_that("misc angle", {
  expect_equal(degree("north")@degree, radian("north")@degree)
  expect_equal(degree("north")@degree, turn("north")@degree)
  expect_equal(degree("north")@degree, turn(turn(.25))@degree)
  expect_identical(unbind(degree(1:2)), list(degree(1), degree(2)))
  expect_identical(degree(1:2)[1], degree(1))
  expect_identical(as.character(degree(2)), "2°")
  expect_identical(as.character(degree(0), digits = 2), "0°")
  expect_identical(as.character(degree(c(1,2))), c("1°", "2°"))
  expect_identical(as.character(degree(-2), digits = 2), "−2°")
  expect_identical(as.character(degree(2.45), digits = 2), "2.45°")
  expect_identical(as.character(radian(2)), "0.64π")
  expect_identical(as.character(radian(0)), "0π")
  expect_identical(as.character(radian(pi)), "π")
  expect_identical(as.character(radian(-pi)), "−π")
  expect_identical(as.character(radian(2 * pi)), "0π")
  expect_identical(as.character(radian(-2 * pi)), "0π")
  expect_identical(as.character(radian(-0.1 * pi)), "−0.1π")
  expect_identical(as.character(turn(0.5)), ".50")
  expect_identical(as.character(turn(0)), "0")
  expect_identical(as.character(turn(1)), "0")
  expect_identical(as.character(turn(-0.5)), "−.50")
  a <- degree(0)
  a@degree <- 20
  expect_identical(a@degree, 20)
  a@radian <- pi
  expect_identical(a@radian, pi)
  a@turn <- 0.5
  expect_identical(a@turn, 0.5)

  # the angle prints in its own unit (degrees), after the turn was set
  expect_output(print(a), '"180\u00b0"', fixed = TRUE)

})

test_that(
  "selection and assignment with angles", {
    x <- degree(1:20)
    expect_identical(x[1:10], degree(1:10))
    x[2] <- degree(100)
    expect_identical(x, degree(c(1,100, 3:20)))
  }
)

test_that("cross-unit conversions", {
  expect_equal(degree(180)@radian, pi)
  expect_equal(degree(180)@turn, 0.5)
  expect_equal(radian(pi)@degree, 180)
  expect_equal(radian(pi)@turn, 0.5)
  expect_equal(turn(0.5)@degree, 180)
  expect_equal(turn(0.5)@radian, pi)
})

test_that("angle wrappers construct numeric, cardinal, and angle inputs", {
  expect_equal(c(degree(degree = c(0, 90, 360))), c(0, 0.25, 1))
  expect_equal(c(radian(radian = c(0, pi / 2, 2 * pi))), c(0, 0.25, 1))
  expect_equal(c(turn(turn = c(0, 0.25, 1))), c(0, 0.25, 1))
  expect_equal(c(degree(degree = "north")), 0.25)
  expect_equal(c(radian(radian = "north")), 0.25)
  expect_equal(c(turn(turn = "north")), 0.25)
  expect_equal(c(degree(degree = ob_angle(0.25))), 0.25)
  expect_equal(c(radian(radian = ob_angle(0.25))), 0.25)
  expect_equal(c(turn(turn = ob_angle(0.25))), 0.25)
})

test_that("ob_angle subclasses accept each other as input", {
  expect_equal(degree(radian(pi))@degree, 180)
  expect_equal(radian(degree(180))@radian, pi)
  expect_equal(turn(degree(180))@turn, 0.5)
})

test_that("arithmetic between two angles keeps the unit of the first", {
  # sums and differences: the size is in turns, the unit is the first angle's
  s <- degree(30) + radian(pi)
  expect_true(S7::S7_inherits(s, degree))
  expect_equal(s@degree, 210)
  d <- radian(pi) - degree(90)
  expect_true(S7::S7_inherits(d, radian))
  expect_equal(d@radian, pi / 2)
  t <- turn(0.5) + degree(90)
  expect_true(S7::S7_inherits(t, turn))
  expect_equal(t@turn, 0.75)
  # as c() does
  expect_identical(class(s), class(c(degree(30), radian(pi))))

  # a quotient of two angles is the ratio of their sizes
  expect_identical(degree(30) / degree(10), 3)
  expect_equal(radian(pi) / turn(0.25), 2)
  expect_equal(degree(c(90, 180)) / degree(45), c(2, 4))

  # products and powers of two angles are errors
  expect_error(degree(30) * degree(2), "cannot be multiplied")
  expect_error(degree(30)^turn(1), "cannot be multiplied")
})

test_that("numeric arithmetic respects the unit of the angle class", {
  expect_equal((degree(10) + 10)@degree, 20)
  expect_equal((radian(1) + 1)@radian, 2)
  expect_equal((turn(0.25) + 0.25)@turn, 0.5)
})

test_that("positive, negative, and upright keep the angle's unit", {
  for (f in list(degree, radian, turn)) {
    a <- f(c(-0.1, 0.1, 0.3))
    expect_identical(class(a@positive), class(a))
    expect_identical(class(a@negative), class(a))
    expect_identical(class(a@upright), class(a))
  }
  expect_identical(degree(-30)@positive, degree(330))
  expect_identical(as.character(degree(seq(0, 330, 30))@upright)[5], "300\u00B0")
})

test_that("upright flips angles in the 91-270 range", {
  expect_equal(degree(45)@upright@degree,  45)
  expect_equal(degree(135)@upright@degree, 315)
  expect_equal(degree(270)@upright@degree,  90)
  expect_equal(degree(315)@upright@degree, 315)
})

test_that("ob_angle default constructor returns empty", {
  expect_equal(length(c(ob_angle())), 0)
})

test_that("ob_angle .data constructor takes turns", {
  expect_equal(ob_angle(0.5)@degree, 180)
  expect_equal(ob_angle(0.25)@radian, pi / 2)
})

test_that("as.character with type argument converts units", {
  expect_identical(as.character(degree(90), type = "radian"), "0.5\u03C0")
  expect_identical(as.character(degree(90), type = "turn"), ".25")
  expect_identical(as.character(turn(0.5), type = "degree"), "180\u00B0")
  expect_identical(as.character(radian()), character(0))
})

test_that("trig at specific values", {
  expect_equal(sin(degree(30)), 0.5)
  expect_equal(cos(degree(60)), 0.5)
  expect_equal(tan(degree(45)), 1)
})

test_that("!= operator", {
  expect_true(degree(90) != degree(45))
  expect_false(degree(90) != degree(90))
  # binding one angle returns it; binding several keeps the first unit
  expect_identical(bind(degree(0)), degree(0))
  b <- bind(list(degree(10), radian(pi)))
  expect_true(S7::S7_inherits(b, degree))
  expect_equal(b@degree, c(10, 180))
})

test_that("str and print show the angle in its unit", {
  expect_output(str(degree(45)), '"45\u00b0"', fixed = TRUE)
  expect_output(str(radian(pi)), '"\u03c0"', fixed = TRUE)
  expect_output(str(turn(0.5)), '".50"', fixed = TRUE)
  expect_output(print(degree(45)), '"45\u00b0"', fixed = TRUE)
  # angles are shown between 0 and 360 degrees
  expect_output(print(degree(c(0, 45, 400))), '"0\u00b0"  "45\u00b0" "40\u00b0"', fixed = TRUE)
})

test_that("bind angles", {
  expect_true(S7::S7_inherits(bind(list(turn(0), degree(60))), turn), TRUE)
  expect_true(S7::S7_inherits(bind(list(radian(0), degree(60))), radian), TRUE)
  expect_true(S7::S7_inherits(bind(list(degree(0), radian(60))), degree), TRUE)
  length(radian())
  bind(list(radian()))
  unlist(list(radian()))
  radian(numeric(0) * pi * 2)
  expect_true(S7::S7_inherits(bind(list(degree(0), radian(60))), degree), TRUE)

})

test_that("c() combines angles into the class of the first", {
  x <- c(degree(25), degree(120))
  expect_true(S7::S7_inherits(x, degree))
  expect_equal(x@degree, c(25, 120))
  # other units are converted, numbers are in the first's unit
  y <- c(degree(90), turn(0.5), 10)
  expect_equal(y@degree, c(90, 180, 10))
  z <- c(radian(pi), degree(90))
  expect_true(S7::S7_inherits(z, radian))
  expect_equal(z@radian, c(pi, pi / 2))
  # one angle alone still gives turns
  expect_equal(c(degree(90)), 0.25)
})

test_that("a number compared with an angle is read in the angle's unit", {
  skip_on_cran()
  # a plain ob_angle is made from turns
  angles <- list(degree(90), radian(pi / 2), turn(0.25), ob_angle(0.25))
  same <- c(90, pi / 2, 0.25, 0.25)
  for (i in seq_along(angles)) {
    a <- angles[[i]]
    n <- same[i]
    expect_true(a == n)
    expect_true(n == a)
    expect_false(a != n)
    expect_false(n != a)
    expect_true(a != n / 2)
    expect_true(n / 2 != a)
    expect_true(a > n / 2)
    expect_true(n / 2 < a)
    expect_false(a < n / 2)
    expect_false(n / 2 > a)
    expect_true(a <= n)
    expect_true(n >= a)
    expect_true(a >= n)
    expect_true(n <= a)
    expect_equal(c(a + n), 0.5)
    expect_equal(c(n - a / 2), 0.125)
  }
  expect_equal(degree(c(0, 45, 90)) > 30, c(FALSE, TRUE, TRUE))
  expect_equal(degree(90) == c(0.25, 90), c(FALSE, TRUE))
  expect_equal(degree(c(45, NA)) == 45, c(TRUE, NA))
})

test_that("angles that round to half a turn, 0, or nothing print well", {
  expect_identical(as.character(radian(c(3.14, -3.14))), c("\u03C0", "\u2212\u03C0"))
  expect_identical(as.character(turn(0.3), digits = 0), "0")
  expect_identical(as.character(degree(c(Inf, 30))), c(NA, "30\u00B0"))
})
