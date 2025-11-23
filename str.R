# install.packages('rsconnect')

# Load libraries
library(dplyr)       # Data manipulation
library(ggplot2)     # Plots
library(lubridate)   # Handle dates
library(zoo)         # Rolling averages
library(tidyr)      # Missing values
library(stringr)    # Text cleaning
library(shiny)

# automatic generation of data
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

#Load the data set
health_data <- read.csv("health_data.csv")
head(health_data)
str(health_data)

# Convert dates and clean data
health_data <- health_data %>%
  mutate(
    onset_date = as.Date(onset_date),
    report_date = as.Date(report_date),
    delay_days = as.numeric(report_date - onset_date)  # days between onset and report
  )
# 
View(health_data)

glimpse(health_data)

# data cleaning
HEALTH_data <- health_data %>%
  distinct() %>%   # Remove duplicates
  mutate(across(where(is.numeric), ~ ifelse(is.na(.), mean(., na.rm = TRUE), .))) %>%   # Fill numeric NAs with mean
  mutate(across(where(is.character), ~ ifelse(is.na(.), names(sort(table(.), decreasing = TRUE))[1], .))) %>%   # Fill text NAs with mode
  mutate(across(where(is.character), str_to_title)) %>%   # Standardize case
  mutate(across(where(is.character), str_trim)) %>%       # Trim spaces
  mutate(across(c(onset_date, report_date), ymd)) %>%     # Convert date columns to proper dates
  mutate(across(where(is.character), as.factor)) %>%      # Convert text columns to factors
  filter(between(delay_days,
                 quantile(delay_days, 0.25) - 1.5 * IQR(delay_days),
                 quantile(delay_days, 0.75) + 1.5 * IQR(delay_days)))  # Remove outliers

View(HEALTH_data)
# Basic summaries
summary(HEALTH_data$age)             # Age stats
table(HEALTH_data$sex)               # Count male/female
table(HEALTH_data$county)            # Count per county
table(HEALTH_data$status)            # Count disease status
table(HEALTH_data$test_result)       # Count positive/negative


# Age distribution
ggplot(HEALTH_data, aes(x=age)) +
  geom_histogram(binwidth = 5, fill="skyblue", color="black") +
  labs(title="Age distribution of patients")


# cases by county
county_cases <- HEALTH_data %>%
  filter(test_result == "Positive") %>%
  group_by(county) %>%
  summarise(total_cases = n())

ggplot(county_cases, aes(x=county, y=total_cases)) +
  geom_col(fill="salmon") +
  labs(title="Positive cases by county")

# trend over time
daily_cases <- HEALTH_data %>%
  filter(test_result == "Positive") %>%
  group_by(onset_date) %>%
  summarise(cases = n()) %>%
  arrange(onset_date) %>%
  mutate(ma_7 = zoo::rollmean(cases, 7, fill = NA))

ggplot(daily_cases, aes(x=onset_date)) +
  geom_line(aes(y=cases), color="blue") +
  geom_line(aes(y=ma_7), color="red", linetype="dashed") +
  labs(title="Daily positive cases (blue) with 7-day rolling average (red)")


# Age group analysis
HEALTH_data <- HEALTH_data %>%
  mutate(age_group = case_when(
    age <= 17 ~ "0-17",
    age <= 35 ~ "18-35",
    age <= 55 ~ "36-55",
    TRUE ~ "56+"
  ))

age_group_cases <- HEALTH_data %>%
  filter(test_result == "Positive") %>%
  group_by(age_group) %>%
  summarise(total_cases = n())

ggplot(age_group_cases, aes(x=age_group, y=total_cases)) +
  geom_col(fill="green") +
  labs(title="Positive cases by age group")


# reporting delays
ggplot(health_data, aes(x=delay_days)) +
  geom_histogram(binwidth = 1, fill="orange", color="black") +
  labs(title="Distribution of reporting delays (days)")


# correlation check
cor(health_data$age, health_data$delay_days)


# regression model
model <- lm(delay_days ~ age + sex + county, data=health_data)
summary(model)

# Fit polynomial regression (degree 2)
poly_model <- lm(delay_days ~ poly(age, 2), data = HEALTH_data)

# View summary
summary(poly_model)

# dashboard
# Shiny UI
# Load and clean data
health_data <- read.csv("health_data.csv") %>%
  mutate(
    onset_date = as.Date(onset_date),
    report_date = as.Date(report_date),
    delay_days = as.numeric(report_date - onset_date)
  ) %>%
  distinct() %>%
  mutate(across(where(is.numeric), ~ ifelse(is.na(.), mean(., na.rm=TRUE), .))) %>%
  mutate(across(where(is.character), ~ ifelse(is.na(.), names(sort(table(.), decreasing=TRUE))[1], .))) %>%
  mutate(across(where(is.character), str_to_title)) %>%
  mutate(across(where(is.character), str_trim)) %>%
  mutate(across(c(onset_date, report_date), ymd)) %>%
  mutate(across(where(is.character), as.factor)) %>%
  filter(between(delay_days,
                 quantile(delay_days,0.25)-1.5*IQR(delay_days),
                 quantile(delay_days,0.75)+1.5*IQR(delay_days))) %>%
  mutate(age_group = case_when(
    age <=17 ~ "0-17",
    age <=35 ~ "18-35",
    age <=55 ~ "36-55",
    TRUE ~ "56+"
  ))

# Shiny UI
ui <- fluidPage(
  titlePanel("Health Data Dashboard"),
  sidebarLayout(
    sidebarPanel(
      selectInput("county_select", "Select County:", 
                  choices = levels(health_data$county), selected = "Nairobi", multiple = TRUE),
      checkboxInput("show_age_hist", "Show Age Distribution", TRUE),
      checkboxInput("show_delay_hist", "Show Reporting Delay", TRUE)
    ),
    mainPanel(
      plotOutput("cases_over_time"),
      plotOutput("county_cases"),
      plotOutput("age_group_cases"),
      plotOutput("age_hist"),
      plotOutput("delay_hist"),
      plotOutput("correlation_plot"),
      verbatimTextOutput("linear_model_summary"),
      verbatimTextOutput("poly_model_summary")
    )
  )
)

# Shiny Server
server <- function(input, output) {
  
  filtered_data <- reactive({
    df <- health_data %>% filter(county %in% input$county_select)
    if(nrow(df) == 0){
      return(NULL)
    } else {
      return(df)
    }
  })
  
  output$cases_over_time <- renderPlot({
    df <- filtered_data()
    if(!is.null(df)){
      daily_cases <- df %>%
        filter(test_result=="Positive") %>%
        group_by(onset_date) %>%
        summarise(cases = n()) %>%
        arrange(onset_date) %>%
        mutate(ma_7 = zoo::rollmean(cases,7,fill=NA))
      
      ggplot(daily_cases, aes(x=onset_date)) +
        geom_line(aes(y=cases), color="blue") +
        geom_line(aes(y=ma_7), color="red", linetype="dashed") +
        labs(title="Daily Positive Cases with 7-day Rolling Average")
    }
  })
  
  output$county_cases <- renderPlot({
    df <- filtered_data()
    if(!is.null(df)){
      county_cases <- df %>%
        filter(test_result=="Positive") %>%
        group_by(county) %>%
        summarise(total_cases=n())
      
      ggplot(county_cases, aes(x=county, y=total_cases)) +
        geom_col(fill="salmon") +
        labs(title="Positive Cases by County")
    }
  })
  
  output$age_group_cases <- renderPlot({
    df <- filtered_data()
    if(!is.null(df) & "age_group" %in% colnames(df)){
      age_group_cases <- df %>%
        filter(test_result=="Positive") %>%
        group_by(age_group) %>%
        summarise(total_cases=n())
      
      ggplot(age_group_cases, aes(x=age_group, y=total_cases)) +
        geom_col(fill="green") +
        labs(title="Positive Cases by Age Group")
    }
  })
  
  output$age_hist <- renderPlot({
    df <- filtered_data()
    if(!is.null(df) & input$show_age_hist){
      ggplot(df, aes(x=age)) +
        geom_histogram(binwidth=5, fill="skyblue", color="black") +
        labs(title="Age Distribution")
    }
  })
  
  output$delay_hist <- renderPlot({
    df <- filtered_data()
    if(!is.null(df) & input$show_delay_hist){
      ggplot(df, aes(x=delay_days)) +
        geom_histogram(binwidth=1, fill="orange", color="black") +
        labs(title="Reporting Delay Distribution")
    }
  })
  
  output$correlation_plot <- renderPlot({
    df <- filtered_data()
    if(!is.null(df) & nrow(df) > 2){
      corr_value <- cor(df$age, df$delay_days)
      ggplot(df, aes(x=age, y=delay_days)) +
        geom_point(alpha=0.4) +
        geom_smooth(method="lm", color="red") +
        labs(title=paste("Correlation between Age and Delay Days =", round(corr_value, 3)))
    }
  })
  
  output$linear_model_summary <- renderPrint({
    df <- filtered_data()
    if(!is.null(df) & nlevels(df$sex) > 1 & nlevels(df$county) > 1){
      model <- lm(delay_days ~ age + sex + county, data = df)
      summary(model)
    } else {
      print("Not enough levels in sex or county to run linear regression.")
    }
  })
  
  output$poly_model_summary <- renderPrint({
    df <- filtered_data()
    if(!is.null(df) & length(unique(df$age)) > 2){
      poly_model <- lm(delay_days ~ poly(age, 2), data = df)
      summary(poly_model)
    } else {
      print("Not enough unique age points to run polynomial regression.")
    }
  })
}

# Run the app
shinyApp(ui = ui, server = server)
