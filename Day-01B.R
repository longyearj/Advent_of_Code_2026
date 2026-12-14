# Advent of Code

# Day 1: Count 3 most common IDs in List, multiply

# Load library
library(dplyr)

# Load demo data
demo <- read.table(here::here('data','01A_demo.csv'),header=FALSE,col.names = 'data')

# Sandbox

reworked <- demo %>% 
      group_by(data) %>% 
        summarise(count=n()) %>%
          arrange(desc(count))

answer = reworked$data[1] * reworked$data[2] * reworked$data[3]

# Function

calc_01A <- function(df){
  reworked <- df %>% group_by(data) %>% summarise(count=n()) %>% arrange(desc(count))
  answer = reworked$data[1] * reworked$data[2] * reworked$data[3]
  return(answer)
}

# Test matches demo answer

print(calc_01A(demo) == 186276)

# Load actual data

live <- read.table(here::here('data','01A_live.csv'),header=FALSE,col.names = 'data')

calc_01A(live)

# Gold Star

# Function

calc_01B <- function(df){
  reworked <- df %>% group_by(data) %>% summarise(count=n()) %>% arrange(count)
  answer = reworked$data[1] * reworked$data[2] * reworked$data[3]
  return(answer)
}

print(calc_01B(demo) == 193050)

calc_01B(live)

# Gold Star
