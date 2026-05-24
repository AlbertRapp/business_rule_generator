as_pred <- function(f) {
  structure(f, class = c("pred", class(f)))
}

is_even <- as_pred(function(x) x %% 2 == 0)
is_positive <- as_pred(function(x) x > 0)
is_larger_than <- function(threshold) {
  force(threshold)
  as_pred(function(x) x > threshold)
}

is_negative <- as_pred(function(x) {
  x < 0
})

# Operator overloading for composition
`&.pred` <- function(e1, e2) {
  e1 <- as_pred(e1)
  e2 <- as_pred(e2)

  as_pred(
    function(...) {
      e1(...) & e2(...)
    }
  )
}

`|.pred` <- function(e1, e2) {
  e1 <- as_pred(e1)
  e2 <- as_pred(e2)

  as_pred(
    function(...) {
      e1(...) | e2(...)
    }
  )
}

`!.pred` <- function(x) {
  x <- as_pred(x)

  as_pred(
    function(...) {
      !x(...)
    }
  )
}

is_even_and_pos <- is_even & is_positive
is_even_and_pos(0)
is_even_and_pos(4)

threshold <- 50
gt50 <- is_larger_than(threshold)
threshold <- 40
gt50(41)

even_or_gt50 <- is_even | is_larger_than(50)
even_or_gt50 <- !is_larger_than(50)
even_or_gt50(49:51)
threshold <- 40
even_or_gt50(49:51)
