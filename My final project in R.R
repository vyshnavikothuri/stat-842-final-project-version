library(ggplot2)
library(tidyverse)
library(mosaic)
library(patchwork)

airbnbdata <- read.csv("/Users/vyshnavikothuri/Downloads/AB_NYC_2019.csv")

head(airbnbdata)

p95 <- quantile(airbnbdata$price, 0.95, na.rm = TRUE)

airbnbdata <- airbnbdata[airbnbdata$price <= p95, ]

ggplot(airbnbdata) + 
  geom_histogram(aes(x = price))

mean(~price, data = airbnbdata)

set.seed(123)
airbnbdata_bootstrap1 = mosaic::resample(airbnbdata)
airbnbdata_bootstrap2 = mosaic::resample(airbnbdata)
airbnbdata_bootstrap3 = mosaic::resample(airbnbdata)
airbnbdata_bootstrap4 = mosaic::resample(airbnbdata)
airbnbdata_bootstrap5 = mosaic::resample(airbnbdata)

vp1 <- ggplot(airbnbdata_bootstrap1, aes(x=neighbourhood_group, y=price, fill=neighbourhood_group)) + 
  geom_violin(trim=FALSE)+
  geom_boxplot(width=0.1, fill="white")+
  labs(title="Plot of price by neighbourhood group",x="Neighbourhood Group", y = "Price ($)")

vp2 <- ggplot(airbnbdata_bootstrap2, aes(x=neighbourhood_group, y=price, fill=neighbourhood_group)) + 
  geom_violin(trim=FALSE)+
  geom_boxplot(width=0.1, fill="white")+
  labs(title="Plot of price by neighbourhood group",x="Neighbourhood Group", y = "Price ($)")

vp3 <- ggplot(airbnbdata_bootstrap3, aes(x=neighbourhood_group, y=price, fill=neighbourhood_group)) + 
  geom_violin(trim=FALSE)+
  geom_boxplot(width=0.1, fill="white")+
  labs(title="Plot of price by neighbourhood group",x="Neighbourhood Group", y = "Price ($)")

vp4 <- ggplot(airbnbdata_bootstrap4, aes(x=neighbourhood_group, y=price, fill=neighbourhood_group)) + 
  geom_violin(trim=FALSE)+
  geom_boxplot(width=0.1, fill="white")+
  labs(title="Plot of price by neighbourhood group",x="Neighbourhood Group", y = "Price ($)")

vp5 <- ggplot(airbnbdata_bootstrap5, aes(x=neighbourhood_group, y=price, fill=neighbourhood_group)) + 
  geom_violin(trim=FALSE)+
  geom_boxplot(width=0.1, fill="white")+
  labs(title="Plot of price by neighbourhood group",x="Neighbourhood Group", y = "Price ($)")

vp1 + vp2 + vp3 + vp4 + vp5

bp1 <-ggplot(airbnbdata_bootstrap1, aes(x=neighbourhood_group, y=price, fill=neighbourhood_group)) +
  geom_boxplot()

bp2 <-ggplot(airbnbdata_bootstrap2, aes(x=neighbourhood_group, y=price, fill=neighbourhood_group)) +
  geom_boxplot()

bp3 <-ggplot(airbnbdata_bootstrap3, aes(x=neighbourhood_group, y=price, fill=neighbourhood_group)) +
  geom_boxplot()

bp4 <-ggplot(airbnbdata_bootstrap4, aes(x=neighbourhood_group, y=price, fill=neighbourhood_group)) +
  geom_boxplot()

bp5 <-ggplot(airbnbdata_bootstrap5, aes(x=neighbourhood_group, y=price, fill=neighbourhood_group)) +
  geom_boxplot()

bp1 + bp2 + bp3 + bp4 + bp5

# strip plot
sp1 <-ggplot(airbnbdata_bootstrap1, aes(x=neighbourhood_group, y=price, fill=neighbourhood_group)) +
  geom_jitter(aes(color = price), # Overlay with jittered points
              position = position_jitter(width = 0.2), # Control jitter amount
              size = 1.5) +
  labs(title="Plot of price by neighbourhood group",x="Neighbourhood Group", y = "Price ($)")

sp2 <-ggplot(airbnbdata_bootstrap2, aes(x=neighbourhood_group, y=price, fill=neighbourhood_group)) +
  geom_jitter(aes(color = price), # Overlay with jittered points
              position = position_jitter(width = 0.2), # Control jitter amount
              size = 1.5) +
  labs(title="Plot of price by neighbourhood group",x="Neighbourhood Group", y = "Price ($)")

sp3 <-ggplot(airbnbdata_bootstrap3, aes(x=neighbourhood_group, y=price, fill=neighbourhood_group)) +
  geom_jitter(aes(color = price), # Overlay with jittered points
              position = position_jitter(width = 0.2), # Control jitter amount
              size = 1.5) +
  labs(title="Plot of price by neighbourhood group",x="Neighbourhood Group", y = "Price ($)")

sp4 <-ggplot(airbnbdata_bootstrap4, aes(x=neighbourhood_group, y=price, fill=neighbourhood_group)) +
  geom_jitter(aes(color = price), # Overlay with jittered points
              position = position_jitter(width = 0.2), # Control jitter amount
              size = 1.5) +
  labs(title="Plot of price by neighbourhood group",x="Neighbourhood Group", y = "Price ($)")

sp5 <-ggplot(airbnbdata_bootstrap5, aes(x=neighbourhood_group, y=price, fill=neighbourhood_group)) +
  geom_jitter(aes(color = price), # Overlay with jittered points
              position = position_jitter(width = 0.2), # Control jitter amount
              size = 1.5) +
  labs(title="Plot of price by neighbourhood group",x="Neighbourhood Group", y = "Price ($)")

sp1+sp2+sp3+sp4+sp5

#bar chart
ggplot(data = airbnbdata_bootstrap1, aes(x = neighbourhood_group, y = price, fill=neighbourhood_group)) +
  geom_col(fill = "pink") +
  labs(title="Plot of price by neighbourhood group",x="Neighbourhood Group", y = "Price ($)")
