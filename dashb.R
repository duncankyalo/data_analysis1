--------------------------------------------------
  Generate synthetic health dataset
--------------------------------------------------
  
set.seed(42)

n <- 3000

health_data <- data.frame(
  patient_id = 1:n,
  age = sample(1:90, n, replace = TRUE),
  sex = sample(c("M","F"), n, replace = TRUE),
  county = sample(c("Nairobi","Kiambu","Kisumu","Mombasa","Nakuru"), n, replace = TRUE),
  onset_date = sample(seq(as.Date("2024-01-01"), as.Date("2024-12-31"), by = "day"), n, replace = TRUE),
  report_date = sample(seq(as.Date("2024-01-02"), as.Date("2025-01-05"), by = "day"), n, replace = TRUE),
  status = sample(c("Confirmed","Suspected","Negative"), n, replace = TRUE),
  test_result = sample(c("Positive","Negative"), n, replace = TRUE)
)

write.csv(health_data, "health_data.csv", row.names = FALSE)

--------------------------------------------------
  Load and clean data
--------------------------------------------------
  
library(dplyr)
library(lubridate)

df <- read.csv("health_data.csv")

df <- df %>%
  mutate(
    onset_date = as.Date(onset_date),
    report_date = as.Date(report_date)
  ) %>%
  filter(test_result != "") %>%
  select(patient_id, age, sex, county, onset_date, report_date, status, test_result)

--------------------------------------------------
  Transformation
--------------------------------------------------
  
  df_daily <- df %>%
  group_by(county, onset_date) %>%
  summarise(cases = sum(test_result == "Positive")) %>%
  ungroup()

df_age_groups <- df %>%
  mutate(age_group = case_when(
    age <= 17 ~ "0-17",
    age <= 35 ~ "18-35",
    age <= 55 ~ "36-55",
    TRUE ~ "56+"
  )) %>%
  group_by(age_group) %>%
  summarise(count_cases = sum(test_result == "Positive"))

--------------------------------------------------
  Visualizations
--------------------------------------------------
  
library(ggplot2)

ggplot(df_daily, aes(onset_date, cases)) +
  geom_line() +
  labs(title = "Daily positive cases")

ggplot(df_age_groups, aes(age_group, count_cases)) +
  geom_col() +
  labs(title = "Cases by age group")

--------------------------------------------------
  Basic epidemiology metrics
--------------------------------------------------
  
  df_epi <- df_daily %>%
  group_by(county) %>%
  arrange(onset_date) %>%
  mutate(
    ma_7 = zoo::rollmean(cases, 7, fill = NA),
    incidence_rate = cases / 100000
  )

--------------------------------------------------
  Simple modelling
--------------------------------------------------
  
  model_data <- df_daily %>%
  group_by(onset_date) %>%
  summarise(total_cases = sum(cases))

model_data <- model_data %>%
  mutate(day_index = as.numeric(onset_date - min(onset_date)))

fit <- lm(total_cases ~ day_index, data = model_data)

summary(fit)

--------------------------------------------------
  Geospatial example (synthetic)
--------------------------------------------------
  
library(sf)

coords <- data.frame(
  county = c("Nairobi","Kiambu","Kisumu","Mombasa","Nakuru"),
  lon = c(36.8219, 36.8301, 34.7617, 39.6682, 36.0667),
  lat = c(-1.2921, -1.0334, -0.0917, -4.0435, -0.3031)
)

geo <- st_as_sf(coords, coords = c("lon","lat"), crs = 4326)

cases_county <- df %>%
  group_by(county) %>%
  summarise(total_pos = sum(test_result == "Positive"))

geo_join <- geo %>%
  left_join(cases_county, by = "county")

plot(geo_join["total_pos"])

--------------------------------------------------
  Simple Shiny dashboard
--------------------------------------------------
  
library(shiny)

ui <- fluidPage(
  titlePanel("Health Dashboard"),
  sidebarLayout(
    sidebarPanel(
      selectInput("county", "Select county", choices = unique(df$county))
    ),
    mainPanel(
      plotOutput("trend"),
      textOutput("summary_text")
    )
  )
)

server <- function(input, output) {
  output$trend <- renderPlot({
    f <- df_daily %>% filter(county == input$county)
    ggplot(f, aes(onset_date, cases)) +
      geom_line() +
      labs(title = paste("Daily cases for", input$county))
  })
  
  output$summary_text <- renderText({
    total <- df %>% filter(county == input$county, test_result == "Positive") %>% nrow()
    paste("Total positive cases:", total)
  })
}

shinyApp(ui, server)