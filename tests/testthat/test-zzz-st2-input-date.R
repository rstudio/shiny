skip_if_not_shinytest2()
library(shinytest2)

# For #4281: `datesdisabled` must work with a non-default `format`, and must
# not corrupt the value of inputs with a 2-digit-year `format` (bootstrap-
# datepicker's setDatesDisabled() re-parses the input text with the display
# format, which turns "12" into year 12 AD).
app <- launch_test_app(function() {
  library(shiny)

  dd <- c("2012-03-01", "2012-03-02")

  ui <- fluidPage(
    dateInput("long", "dd/mm/yyyy + datesdisabled",
      value = "2012-02-29", format = "dd/mm/yyyy", datesdisabled = dd),
    dateInput("yy_plain", "mm/dd/yy, no datesdisabled",
      value = "2012-02-29", format = "mm/dd/yy"),
    dateInput("yy_dd", "mm/dd/yy + datesdisabled",
      value = "2012-02-29", format = "mm/dd/yy", datesdisabled = dd)
  )

  server <- function(input, output, session) {}

  shinyApp(ui, server)
})

# Open the picker, go to the next month (March 2012), and return the
# (in-month) days that are shown as disabled.
disabled_days_in_next_month <- function(id) {
  app$get_js(sprintf(
    "(function() {
       var $i = $('#%s input');
       $i.bsDatepicker('show');
       var $days = $i.data('datepicker').picker.find('.datepicker-days');
       $days.find('.next').click();
       var days = $days.find('td.day.disabled')
         .not('.old, .new').map(function() { return $(this).text(); }).get();
       $i.bsDatepicker('hide');
       return days;
     })()", id
  ))
}

test_that("dateInput() keeps its value and disables dates for any format", {
  expect_equal(app$get_value(input = "long"), as.Date("2012-02-29"))
  expect_equal(app$get_value(input = "yy_plain"), as.Date("2012-02-29"))
  expect_equal(app$get_value(input = "yy_dd"), as.Date("2012-02-29"))

  expect_equal(unlist(disabled_days_in_next_month("long")), c("1", "2"))
  expect_equal(unlist(disabled_days_in_next_month("yy_dd")), c("1", "2"))
  expect_length(disabled_days_in_next_month("yy_plain"), 0)
})

test_that("date ranges and date updates can disable specific dates", {
  dates_app <- launch_test_app(function() {
    library(shiny)

    ui <- fluidPage(
      dateInput("single", "Date", value = "2012-03-03", format = "mm/dd/yy",
        datesdisabled = "2012-03-04"),
      dateRangeInput("range", "Dates", start = "2012-03-03", end = "2012-03-19",
        format = "dd/mm/yy", datesdisabled = as.Date(c("2012-03-05", "2012-03-07"))),
      actionButton("disable", "Disable"),
      actionButton("clear", "Clear")
    )
    server <- function(input, output, session) {
      observeEvent(input$disable, {
        updateDateInput(session, "single", datesdisabled = "2012-03-08")
      })
      observeEvent(input$clear, {
        updateDateInput(session, "single", datesdisabled = character(0),
          value = "2012-03-08")
      })
    }
    shinyApp(ui, server)
  })

  disabled_days <- function(selector) {
    dates_app$get_js(sprintf(
      "(function() {
        var $input = $(%s);
        $input.bsDatepicker('show');
        var days = $input.data('datepicker').picker.find('td.day.disabled')
          .not('.old, .new').map(function() { return $(this).text(); }).get();
        $input.bsDatepicker('hide');
        return days;
      })()", jsonlite::toJSON(selector, auto_unbox = TRUE)
    ))
  }

  expect_equal(unlist(disabled_days("#single input")), "4")
  expect_equal(unlist(disabled_days("#range input:first")), c("5", "7"))
  expect_equal(unlist(disabled_days("#range input:last")), c("5", "7"))

  dates_app$click("disable")
  dates_app$wait_for_js(
    "$('#single input').data('datepicker').o.datesDisabled[0]?.getUTCDate() === 8"
  )
  expect_equal(unlist(disabled_days("#single input")), "8")
  expect_equal(dates_app$get_value(input = "single"), as.Date("2012-03-03"))

  dates_app$click("clear")
  dates_app$wait_for_js(
    "$('#single input').data('datepicker').o.datesDisabled.length === 0"
  )
  expect_length(disabled_days("#single input"), 0)
  expect_equal(dates_app$get_value(input = "single"), as.Date("2012-03-08"))
})
