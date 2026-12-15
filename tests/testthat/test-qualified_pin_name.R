fake_connect_board <- function(account = "alice") {
  structure(list(account = account), class = c("pins_board_connect", "pins_board"))
}

test_that("a short name on a Connect board gets the board's user name", {
  expect_equal(qualified_pin_name(fake_connect_board(), "my_dag"), "alice/my_dag")
})

test_that("a name that already has a user name is unchanged", {
  expect_equal(qualified_pin_name(fake_connect_board(), "bob/my_dag"), "bob/my_dag")
})

test_that("names on other boards are unchanged", {
  expect_equal(qualified_pin_name(pins::board_temp(), "my_dag"), "my_dag")
})
