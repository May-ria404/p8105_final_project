library(dplyr)
 library(readr)
library(shiny)

gyms = read_csv("data/nearby_gyms.csv", show_col_types = FALSE)
hours = read_csv("data/hours.csv", show_col_types = FALSE)
routes = read_csv("data/transit_estimates.csv", show_col_types = FALSE)

# Each row describes one gym on one day of the week.
schedule = hours |>
  left_join(gyms, by = "gym_id") |>
  left_join(routes, by = "gym_id") |>
  mutate(one_way = motion_minutes + if_else(paid_trip, 6, 0))

# Estimate costs for the selected training period.
price_visits = function(months = 1, visits_week = 4) {
  visits = if (months == 0) 1 else 4 * months * visits_week
  gyms |>
    left_join(routes, by = "gym_id") |>
    mutate(
      membership = case_when(
        months == 0 ~ day_rate,
        unit == "term" & months == 1 ~ rate,
        unit == "term" ~ NA_real_,
        TRUE ~ rate * pmax(months, minimum_months) + enrollment_known +
          if_else(gym_id == "nysc_145" | months == 3, annual_known, 0)
      ),
      fare = if_else(paid_trip, 6 * visits, 0),
      cost = round(membership + fare, 2),
      travel_hours = round(2 * (motion_minutes + 6 * paid_trip) * visits / 60, 1)
    ) |>
    filter(!is.na(cost)) |>
    select(gym_id, membership, fare, cost, travel_hours)
}

# Check each workout against gym hours and the return deadline.
find_gyms = function(weekday = "Sat", depart = 1050, home_by = 1380, workout = 40,
                     needs = character(), months = 1, visits_week = 4) {
  schedule |>
    filter(day == weekday, if_all(all_of(needs), ~ .x == 1)) |>
    mutate(start = pmax(depart + one_way, open_hour * 60),
           finish = start + workout, back = finish + one_way) |>
    filter(finish <= close_hour * 60, back <= home_by) |>
    inner_join(price_visits(months, visits_week), by = "gym_id") |>
    arrange(one_way, cost, gym) |>
    select(gym, one_way, estimated_route_km, start, finish, back, cost, travel_hours)
}

clock_time = function(minutes) {
  sprintf("%02d:%02d", minutes %/% 60, minutes %% 60)
}

days = c("Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun")
minutes = seq(0, 23 * 60 + 30, by = 30)
times = setNames(minutes, clock_time(minutes))


ui = fluidPage(
  titlePanel("CUIMC Workout Planner"),
  sidebarLayout(
    sidebarPanel(
      selectInput("weekday", "Training day", days, selected = "Sat"),
      selectInput("depart", "Leave 50 Haven at", times, selected = 1050),
      selectInput("home", "Return by", times, selected = 1380),
      numericInput("workout", "Workout length (minutes)", 40, min = 1),
      checkboxGroupInput("needs", "Required facilities",
        choices = c("Barbell squat rack" = "rack_documented",
                    "Cardio equipment" = "cardio_documented",
                    "Sauna" = "sauna_documented",
                    "Basketball court" = "court_documented")),
      selectInput("period", "Training period",
        c("One visit" = 0, "Four weeks" = 1, "Twelve weeks" = 3), selected = 1),
      conditionalPanel("input.period != '0'",
        sliderInput("frequency", "Visits per week", min = 1, max = 7, value = 4))
    ),
    mainPanel(
      h3("Matching gyms"),
      p("Compare trips from 50 Haven, ordered by estimated travel time."),
      div(style = "overflow-x: auto;", tableOutput("matches")),
      tags$details(tags$summary("How estimates work"),
        p("Prices reflect November 22, 2026 and include known minimum commitments. Each paid ride adds $3 and six minutes of waiting. A month represents four training weeks."),
        p("Facilities require branch-level evidence. Basketball open-play times may differ from building hours."))
    )
  )
)

server = function(input, output, session) {
  output$matches = renderTable({
    depart = as.numeric(input$depart)
    home = as.numeric(input$home)
    validate(need(home > depart, "Choose a return time after departure."),
             need(isTRUE(input$workout > 0), "Enter a positive workout length."))
  
    matches = find_gyms(
      weekday = input$weekday, depart = depart, home_by = home,
      workout = input$workout, needs = as.character(input$needs),
      months = as.numeric(input$period), visits_week = input$frequency
    )
  
    validate(need(nrow(matches) > 0, "No matches. Try leaving earlier or removing a facility."))
    matches |>
      transmute(Gym = gym, `One way (min)` = one_way,
                `Route (km)` = estimated_route_km,
                Workout = paste(clock_time(start), clock_time(finish), sep = " to "),
                `Home by` = clock_time(back),
                `Estimated cost` = sprintf("$%.2f", cost),
                `Total commute (h)` = travel_hours)
  }, digits = 1, striped = TRUE)
}

shinyApp(ui, server)
