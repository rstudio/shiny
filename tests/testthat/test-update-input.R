test_that("Radio buttons and checkboxes work with modules", {
  createModuleSession <- function(moduleId) {
    session <- as.environment(list(
      ns = NS(moduleId),
      sendInputMessage = function(inputId, message) {
        session$lastInputMessage = list(id = inputId, message = message)
      }
    ))
    class(session) <- "ShinySession"
    session
  }

  sessA <- createModuleSession("modA")

  updateRadioButtons(sessA, "test1", label = "Label", choices = letters[1:5])
  resultA <- sessA$lastInputMessage

  expect_equal(resultA$id, "test1")
  expect_equal(as.character(resultA$message$label$html), "Label")
  expect_equal(resultA$message$value, "a")
  expect_match(resultA$message$options, '"modA-test1"')
  expect_no_match(resultA$message$options, '"test1"')

  sessB <- createModuleSession("modB")

  updateCheckboxGroupInput(sessB, "test2", label = icon("eye"), choices = LETTERS[1:5])
  resultB <- sessB$lastInputMessage

  expect_equal(resultB$id, "test2")
  expect_length(resultB$message$label, 2)
  expect_s3_class(resultB$message$label$html, "html")
  expect_null(resultB$message$value)
  expect_match(resultB$message$options, '"modB-test2"')
  expect_no_match(resultB$message$options, '"test2"')
})

test_that("updateSelectizeInput(server = TRUE) selects the bookmarked value", {
  createSession <- function(query, moduleId = NULL) {
    session <- as.environment(list(
      ns = NS(moduleId),
      restoreContext = RestoreContext$new(query),
      registerDataObj = function(name, data, filterFunc) {
        session$lastData <- data
        "url"
      },
      sendInputMessage = function(inputId, message) {
        session$lastInputMessage <- message
      }
    ))
    class(session) <- "ShinySession"
    session
  }
  choices <- c("Day", "Week", "Month")
  query <- paste0(
    "?_inputs_",
    "&single=", URLencode('"Week"', reserved = TRUE),
    "&multi=", URLencode('["Week","Month"]', reserved = TRUE),
    "&m-x=", URLencode('"Month"', reserved = TRUE),
    "&bad=5"
  )

  session <- createSession(query)
  updateSelectizeInput(session, "single", choices = choices, server = TRUE)
  expect_equal(session$lastInputMessage$value, "Week")
  expect_equal(attr(session$lastData, "selected_value"), "Week")

  updateSelectizeInput(session, "multi", choices = choices, server = TRUE)
  expect_equal(session$lastInputMessage$value, c("Week", "Month"))

  # An explicit `selected` wins over the bookmarked value
  updateSelectizeInput(session, "single", choices = choices, selected = "Day", server = TRUE)
  expect_equal(session$lastInputMessage$value, "Day")

  # Values that aren't character are ignored
  updateSelectizeInput(session, "bad", choices = choices, server = TRUE)
  expect_null(session$lastInputMessage$value)

  # Not restoring: nothing is selected
  updateSelectizeInput(session, "other", choices = choices, server = TRUE)
  expect_null(session$lastInputMessage$value)

  # Module input ids are namespaced
  modSession <- createSession(query, "m")
  updateSelectizeInput(modSession, "x", choices = choices, server = TRUE)
  expect_equal(modSession$lastInputMessage$value, "Month")

  # A bookmarked value that is no longer a choice is dropped
  session <- createSession(query)
  updateSelectizeInput(session, "single", choices = c("Day", "Month"), server = TRUE)
  expect_null(session$lastInputMessage$value)
  updateSelectizeInput(session, "multi", choices = c("Day", "Month"), server = TRUE)
  expect_equal(session$lastInputMessage$value, "Month")

  # Nested choices (optgroups) are matched too
  session <- createSession(query)
  updateSelectizeInput(
    session, "single", choices = list(a = c("Day", "Week"), b = "Month"), server = TRUE
  )
  expect_equal(session$lastInputMessage$value, "Week")

  # After the first flush, the restored value is used up
  session <- createSession(query)
  updateSelectizeInput(session, "single", choices = choices, server = TRUE)
  session$restoreContext$flushPending()
  updateSelectizeInput(session, "single", choices = choices, server = TRUE)
  expect_null(session$lastInputMessage$value)

  # ... even if it was never read during the first flush
  session <- createSession(query)
  session$restoreContext$flushPending()
  updateSelectizeInput(session, "single", choices = choices, server = TRUE)
  expect_null(session$lastInputMessage$value)
})

test_that("server selectize searches fields in row order and retains selected values", {
  data <- data.frame(label = rep("red", 5000), city = "hill", value = 1:5000)
  data$city[2] <- "Red Hill"
  data$label[4500:4501] <- "hill red"
  attr(data, "selected_value") <- 5000L
  search <- function(conjunction) {
    req <- list(QUERY_STRING = paste0(
      'field=["label","city"]&query=red%20hill&value=value&maxop=3&conju=',
      conjunction
    ))
    jsonlite::fromJSON(selectizeJSON(data, req)$content)$value
  }
  expect_equal(search("and"), c(2, 4500, 5000))
  expect_equal(search("or"), c(1, 2, 5000))
})

test_that("numericInput() renders a placeholder attribute", {
  withPlaceholder <- numericInput("n", "Number", value = 5, placeholder = "Enter a number")
  expect_match(as.character(withPlaceholder), 'placeholder="Enter a number"')

  withoutPlaceholder <- numericInput("n", "Number", value = 5)
  expect_no_match(as.character(withoutPlaceholder), "placeholder")
})

test_that("updateNumericInput() includes placeholder in the message", {
  createSession <- function() {
    session <- as.environment(list(
      sendInputMessage = function(inputId, message) {
        session$lastInputMessage <- list(id = inputId, message = message)
      }
    ))
    class(session) <- "ShinySession"
    session
  }

  session <- createSession()
  updateNumericInput(session, "n", placeholder = "Enter a number")
  expect_equal(session$lastInputMessage$message$placeholder, "Enter a number")

  # Unset by default, like the other updateNumericInput() arguments
  session <- createSession()
  updateNumericInput(session, "n", value = 5)
  expect_null(session$lastInputMessage$message$placeholder)
})
