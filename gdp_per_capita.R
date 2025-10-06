#####################
## Population data ##
#####################

library(tidyverse)
library(magrittr)
library(readxl)

monthly_pop <- read_csv2("ipeadata_population_monthly.csv")[,1:2]
names(monthly_pop) <- c("Date", "Population")
monthly_pop %<>% mutate(Date = as.character(Date),
                        Population = Population *1000)

yearly_pop <- read_xlsx("ipeadata_population_yearly.xlsx")
names(yearly_pop) <- c("Date", "Population")

### 0. Harmonization: Adjust yearly_pop so its overlapping period (2012)
# matches the yearly mean from monthly_pop.
# First, convert Date columns to datetime format.
monthly_pop <- monthly_pop %>% 
  mutate(Date = ymd(paste0(Date, "01")))
yearly_pop <- yearly_pop %>% 
  mutate(Date = ymd(paste0(Date, "0101")))

# Define the overlapping years.
match_years <- 2012

# Extract the yearly_pop values for the overlapping period.
yearly_match <- yearly_pop %>%
  filter(year(Date) %in% match_years) %>%
  mutate(Year = year(Date)) %>%
  select(Year, Population)

# Compute the common scaling factor as the mean ratio.
scaling_factor <- as.numeric(monthly_pop[1,"Population"]/yearly_match[1,"Population"])

# Adjust the entire yearly_pop series.
yearly_pop <- yearly_pop %>% 
  mutate(Population = Population * scaling_factor)

### 1. For periods with monthly data (2012–2022), aggregate to quarterly by taking the mean monthly observation of each quarter.
quarterly_from_monthly <- monthly_pop %>% 
  group_by(Year = year(Date), Quarter = quarter(Date)) %>% 
  mutate(Population = mean(Population)) %>%
  filter(Date == min(Date)) %>% 
  ungroup() %>% 
  select(Date, Population)

### 2. For periods without monthly data (1994–2011), generate quarterly data via cubic spline interpolation on yearly data.
q_dates_yearly <- seq.Date(from = as.Date("1994-01-01"), to = as.Date("2011-12-31"), by = "quarter")
yearly_pre <- yearly_pop %>% filter(year(Date) < 2012)
spline_res <- spline(x = as.numeric(yearly_pre$Date), 
                     y = yearly_pre$Population, 
                     xout = as.numeric(q_dates_yearly), 
                     method = "fmm")
quarterly_from_yearly <- data.frame(Date = q_dates_yearly, Population = spline_res$y)

### 3. Combine the two quarterly series and sort by Date.
quarterly_pop <- bind_rows(quarterly_from_yearly, quarterly_from_monthly) %>% 
  arrange(Date)

### 4. Plot monthly, yearly, and quarterly series together.
ggplot() +
  geom_line(data = monthly_pop, aes(x = Date, y = Population, color = "Monthly")) +
  geom_line(data = yearly_pop, aes(x = Date, y = Population, color = "Yearly")) +
  geom_line(data = quarterly_pop, aes(x = Date, y = Population, color = "Quarterly")) +
  labs(title = "Population Series Comparison",
       x = "Date",
       y = "Population",
       color = "Series") +
  theme_minimal()


####################
## GDP per Capita ##
####################

# Get aggregate value added from another sheet.
gdp <- read_xlsx("industrialization_rate.xlsx", sheet = "IBGE Data")[-c(1:2),c(1,7)]
names(gdp) <- c("Date", "GDP")
gdp %<>% mutate(GDP = as.numeric(GDP)*1000000,
                year = as.numeric(str_extract(Date, "^\\d{4}")),
                quarter = str_extract(Date, "(?<=\\.)[IV]+"),
                month = case_when(
                  quarter == "I"   ~ "01",
                  quarter == "II"  ~ "04",
                  quarter == "III" ~ "07",
                  quarter == "IV"  ~ "10"
                ),
                Date = as.Date(paste(year, month, "01", sep = "-"))
              ) %>%
  select(-year, -quarter, -month)

gdp_per_capita <- gdp %>% left_join(quarterly_pop, by = "Date") %>%
  mutate(GDPpercapita = GDP/Population)

ggplot() +
  geom_line(data = gdp_per_capita, aes(x = Date, y = GDPpercapita))


writexl::write_xlsx(gdp_per_capita,"GDPpc.xlsx")









