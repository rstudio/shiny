# sliderInput() warns about and reorders a decreasing range (#3020)

    Code
      si <- sliderInput("a", "a", min = 1, max = 20, value = c(10, 1))
    Condition
      Warning:
      In sliderInput(): `value` should be in increasing order; using value = c(1, 10).

