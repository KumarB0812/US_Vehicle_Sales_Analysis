# Bhupendra Kumar
# Dr. Murchtricia Jones
# DCS-510
# 13th Oct 2024

install.packages("tidyverse")
install.packages("dplyr")
install.package("ggplot2")
install.packages("dlookr")

library(tidyverse)
library(dplyr)
library(ggplot2)
library(dlookr)


# US Cars'data was scraped from https://datasetsearch.research.google.com/ 
# This dataset included Information about 28 brands of clean and used vehicles
# for sale in US. Twelve features were assembled for each car in the dataset.

cars_data = read.csv("D://USA_cars_datasets.csv")
View(cars_data)
summary(cars_data)
str(cars_data)


# Generated 3 qustions:

# Question 1: How brand of a vehicle matters in terms of price? Which car brand
# tend to have a higher price than other despite the fact that the other brand
# has low milage on it?


# Question 2: Which car brand is selling the most vehicle in different states of
# the USA? Is there a relationship between the type (mpv, van, etc) of a vehicle
# selling in a particular state?


# Question 3: How title of a vehicle affects its value? Is there any relationship
# between the type of title i.e salvage, clean and the value? Does it apply on 
# every car brand or specific ones?


print(sum(is.na(cars_data)))
print(colSums(is.na(cars_data))) # to find out if there is NA values in data set.

any_blank = colSums(sapply(cars_data, function(x) nchar(x) == 0))
print(any_blank) # to find out if there are blank values in the data set.


print(summary(cars_data)) # to find the mean, median and mode
var(cars_data) # to find the variance across variables


# to find standard deviation of the numeric values.
print(sapply(cars_data[sapply(cars_data, is.numeric)], sd,))



# First Graph: Scatter plot
options(scipen = 999) # to avoid converting numbers into scientific notation.

cars_data %>%
  # filtered the data to ignore outliers.
  filter(price > 0, mileage < 600000, price < 80000) %>%
  
  ggplot(aes(price, mileage, colour = brand))+
  geom_point(size = 4, alpha = 0.5)+
  labs(title = "Car Brand Price Comparision",
       x = "Price (in Dollar)",
       y = "Mileage (in Miles)",
       colour = "Brands")+
  theme_grey()


# Second Graph: Bar Chart

cars_data %>%
  ggplot(aes(brand, fill = state))+
  geom_bar(colour = "grey")+
  #below line of code is to adjust the X axis variable name so it can fit.
  theme(axis.text.x = element_text(hjust = 1, angle = 50))+
  labs(title = "State Vise Sales", x = "Brand Name", y = "No. of vehicles",
       fill = "Brands")


# Third Graph: Box plot


cars_data %>%
  filter(price < 60000) %>%
  ggplot(aes(brand, price, colour = title_status))+
  geom_boxplot()+
  theme(axis.text.x = element_text(hjust = 1, angle = 50))+
  labs(title = "Clean vs. Salvage Vehicle value", x = "Brand Name", y = "Price (in Dollars)",
       colour = "Title Type")


# Fourth Graph: Density Graph

cars_data %>%
  # filtered the data to ignore outliers.
  filter(price > 0) %>%
  ggplot(aes(price, fill = title_status))+
  geom_density(alpha = 0.5)+
  labs(title = "Probability Density of Price of cars",
       x = "Price (in US Dollars)",
       y = "Probability",
       fill = "Title Type")+
  theme_gray()



# Fifth graph: Heatmap

cars_data %>%
  # filtered the data to avoid outliers and show meaningful visulization.
  filter(price > 0, year > 2000) %>%
  ggplot(aes(year, brand))+
  geom_tile(aes(fill = price), alpha = 0.7)+
  scale_fill_viridis_c()+
  labs(title = "Car Prices Across Brands Over the Years",
       x = "Year",
       y = "Brand",
       fill = "Price \n(in US Dollars)")+
  theme_minimal()


# Other findings about the dataset:

# Used dlookr package function to find out correlation, skewness, kurtosis and
# other statistics such as mean, median, mode, variation and standard deviation.
# dlookr package can be very helpful while doing EDA on datasets.

View(describe(cars_data))

View(normality(cars_data))

View(correlate(cars_data))

plot_correlate(cars_data)



        