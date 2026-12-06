---
title: "Exam 2"
author: "Harrison Kerr"
date: "2025-10-18"
output: word_document
---

```{r setup, include=FALSE}
knitr::opts_chunk$set(echo = TRUE)
```

Load libraries and import data 
```{r}
library(readxl) #reading in data in xlsx format
library(dplyr) #cleaning and transforming data
library(ggplot2) #creating plots 
library(caTools) #partitioning data for train/test

df<- read_excel("C:/Users/harry/Downloads/House prices.xlsx")
df
```

```{r}
MLR<- lm(Sale_amount~., data = df)
MLRint1<-lm(Sale_amount~.+Type*Town, data = df)

summary(MLR)
summary(MLRint1)
```

```{r}
kruskal.test(Type ~ Sqft_lot, data=df)
```
```{r}
MLRint2<-lm(Sale_amount~.+Type*Sqft_lot, data = df)
summary(MLRint2)
```
```{r}
MLRint3<-lm(Sale_amount~.+Sqft_home*Baths, data = df)
summary(MLRint3)
```
```{r}
ggplot(df, aes(x= Sqft_home, y= Baths))+
  geom_point(color="purple")
```
```{r}
SLR1<- lm(Sale_amount~Sqft_lot, data = df)
SLR2<- lm(Sale_amount~Sqft_lot + I(Sqft_lot^2), data = df)

summary(SLR1)
summary(SLR2)
```
```{r}
ggplot(df, aes(x= Sqft_lot, y= Sale_amount))+
  geom_point(color="purple")
```
```{r}
df <- df %>%
  mutate(log_sqft_lot = log(Sqft_lot))
```

```{r}
MLRint4<-lm(Sale_amount~., data = df)
summary(MLRint4)
```
```{r}
hist(df$log_sqft_lot)
```

