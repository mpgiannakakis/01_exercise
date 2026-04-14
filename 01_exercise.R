library(here)
library(tidyverse)

a <- read_csv("data/raw/insurance_with_date.csv")
read_csv("data/raw/insurance_with_date.csv")

b <- read.csv("data/raw/insurance_with_date.csv")
read.csv("data/raw/insurance_with_date.csv")

library(dplyr)
library(lubridate)

a$sex<-as.factor(a$sex)
a$region<-as.factor(a$region)

a$more_than_2_children <- a$children > 2

a$smokes_logical <- a$smoker == "yes"

a$smokes_logical&a$more_than_2_children
x <- a$smokes_logical&a$more_than_2_children

a$date_plus_6m <- as.Date(a$date) + 180
y <- a$date_plus_6m <- as.Date(a$date) + 180

plot(mtcars$disp, mtcars$hp,
     xlab = "displacement (cu. in.)",
     ylab = "power (hp)",
     main = "Scatter plot in base plot")

library(ggplot2)

ggplot(mtcars, aes(x = disp, y = hp)) +
  geom_point() +
  xlab("displacement (cu. in.)") +
  ylab("power (hp)") +
  ggtitle("Scatter plot in ggplot")

library(dplyr)
library(lubridate)
library(readr)

covid <- read_csv("data/raw/COVID19Cases_geoRegion.csv")

covid

library(dplyr)
library(lubridate)
library(readr)

data_ebola <- read.csv("data/raw/ebola.csv")

data_ebola <- data_ebola %>% arrange(Date)

data_ebola

data_ebola_cum_cases <- data_ebola %>% 
  select(date = Date, country = Country, cum_conf_cases = Cum_conf_cases) %>% 
  filter(date <= ymd("2015-03-31") & 
           (country == "Liberia" | country ==  "Guinea" | country == "United States of America"))

data_ebola_cum_cases

# load libraries
library(dplyr)
library(lubridate)
library(readr)

# read Ebola data
data_ebola <- read_csv("data/raw/ebola.csv")

# sort data_ebola by date
data_ebola <- data_ebola %>% arrange(Date)

data_ebola

# filter data_ebola: cumulative number of confirmed cases in Guinea, 
# Liberia and Sierra Leone before 31 March 2015 
data_ebola_cum_cases <- data_ebola %>% 
  select(date = Date, country = Country, cum_conf_cases = Cum_conf_cases) %>% 
  filter(date <= ymd("2015-03-31") & 
           (country == "Guinea" | country ==  "Liberia" | country == "Sierra Leone"))

data_ebola_cum_cases

library(ggplot2)

ggplot_ebola_cum_cases_point <- ggplot(data = data_ebola_cum_cases,
                                 mapping = aes(x = date, y = cum_conf_cases)) + 
  geom_point()

ggplot_ebola_cum_cases_point

ggplot_ebola_cum_cases_line <- ggplot(data = data_ebola_cum_cases,
                                      mapping = aes(x = date, y = cum_conf_cases)) + 
  geom_line(mapping = aes(group = country))

ggplot_ebola_cum_cases_line

ggplot_ebola_cum_cases_col <- ggplot(data = data_ebola_cum_cases,
                                     mapping = aes(x = date, y = cum_conf_cases)) + 
  geom_col(position = "stack")

ggplot_ebola_cum_cases_col

ggplot_ebola_cum_cases_point <- ggplot(data = data_ebola_cum_cases,
                                       mapping = aes(x = date, y = cum_conf_cases)) + 
  geom_point(alpha = 0.8, colour = "blue", fill = "pink", shape = 21, size = 1.5, stroke = 1.5)

ggplot_ebola_cum_cases_point

ggplot_ebola_cum_cases_line <- ggplot(data = data_ebola_cum_cases,
                                      mapping = aes(x = date, y = cum_conf_cases)) + 
  geom_line(mapping = aes(group = country),
            alpha = 0.8, colour = "pink", linetype = "solid", linewidth = 2)

ggplot_ebola_cum_cases_line

ggplot_ebola_cum_cases_col <- ggplot(data = data_ebola_cum_cases,
                                    mapping = aes(x = date, y = cum_conf_cases)) + 
  geom_col(position = "stack", aplha = 0.5, fill = "green", linetype = "solid", linewidth = 0.5, width = 0.7)

ggplot_ebola_cum_cases_col

ggplot_ebola_cum_cases_point <- ggplot(data = data_ebola_cum_cases,
                                       mapping = aes(x = date, y = cum_conf_cases)) + 
  geom_point(alpha = 0.8, colour = "blue", fill = "pink", shape = 4, size = 1.5, stroke = 1.5)

ggplot_ebola_cum_cases_point

ggplot_ebola_cum_cases_point <- ggplot(data = data_ebola_cum_cases,
                                       mapping = aes(x = date, y = cum_conf_cases)) + 
  geom_point(alpha = 0.8, colour = "blue", fill = "pink", shape = 3, size = 1.5, stroke = 1.5)

ggplot_ebola_cum_cases_point

ggplot_ebola_cum_cases_point <- ggplot(data = data_ebola_cum_cases,
                                       mapping = aes(x = date, y = cum_conf_cases, fill = country, colour = country)) + 
  geom_point(alpha = 0.8, shape = 21, size = 1.5, stroke = 1.5)

ggplot_ebola_cum_cases_point

ggplot_ebola_cum_cases_point <- ggplot(data = data_ebola_cum_cases,
                                       mapping = aes(x = date, y = cum_conf_cases, fill = country, colour = country)) + 
  geom_point(alpha = 0.8, shape = 21, size = 1.5, stroke = 1.5) +
  geom_line(colour="red")

ggplot_ebola_cum_cases_point






ggplot_ebola_cum_cases_col <- ggplot(data = data_ebola_cum_cases,
                                     mapping = aes(x = date, y = cum_conf_cases, fill = country, colour = country)) + 
  geom_col(position = "stack", alpha = 0.7, 
           linetype = "solid", linewidth = 0.5, width = 0.7)

ggplot_ebola_cum_cases_col

ggplot_ebola_cum_cases_col <- ggplot(data = data_ebola_cum_cases,
                                     mapping = aes(x = date, y = cum_conf_cases, fill = country, colour = country)) + 
  geom_col(position = "stack", alpha = 0.7, 
           linetype = "solid", linewidth = 0.5, width = 0.7)

ggplot_ebola_cum_cases_col

ggplot_ebola_cum_cases_point <- ggplot(data = data_ebola_cum_cases,
                                       mapping = aes(x = date, y = cum_conf_cases, fill = country, colour = country)) + 
  geom_point(alpha = 0.8, shape = 21, size = 1.5, stroke = 1.5) +
  ggtitle(label = "number of cumulative confirmed cases per country") +
  xlab(label = "date") +
  ylab(label = "number of cumulative confirmed cases")

ggplot_ebola_cum_cases_point

ggplot_ebola_cum_cases_point <- ggplot(data = data_ebola_cum_cases,
                                       mapping = aes(x = date, y = cum_conf_cases, fill = country, colour = country)) + 
  geom_point(alpha = 0.8, shape = 21, size = 1.5, stroke = 1.5) +
  scale_fill_manual(name = "country",
                    breaks = c("Guinea", "Liberia", "Sierra Leone"),
                    values = c("pink", "blue", "orange"),
                    labels = c("Guinea", "Liberia", "Sierra Leone")) +
  scale_colour_manual(name = "country",
                      breaks = c("Guinea", "Liberia", "Sierra Leone"),
                      values = c("pink", "blue", "orange"),
                      labels = c("Guinea", "Liberia", "Sierra Leone")) +
  scale_x_date(breaks = ymd(c("2015-03-30", "2015-03-01", "2015-02-01", 
                              "2015-01-01")),
               labels = c("1 January","24 February", "1 March", "30 March"),
               limits = ymd(c("2014-08-29", "2015-03-31"))) +
  scale_y_continuous(breaks = seq(from = 0, to = 9000, by = 200),
                      limits = c(0, 9000))
  ggtitle(label = "number of cumulative confirmed cases per country") +
  xlab(label = "date") +
  ylab(label = "number of cumulative confirmed cases")

ggplot_ebola_cum_cases_point
