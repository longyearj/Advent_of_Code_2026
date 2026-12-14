# Day 2 Robot Waypoints

library(stringr)
pattern = 'roygbvroygbv'

# Sandbox

current_wp = 'y'
instruction = 'o'
zeroed_pattern = substr(pattern,str_locate(pattern,current_wp)+1,nchar(pattern))
moves = str_locate(zeroed_pattern, instruction)[1]

# Functions
move_bot <- function(current_wp, instruction, pattern){
  zeroed_pattern = substr(pattern,str_locate(pattern,current_wp)+1,nchar(pattern))
  moves = str_locate(zeroed_pattern, instruction)[1]
  return(moves)
}

bot_sequence <- function(starting_wp, instruction, pattern){
  move_count = 0
  instruction_array = t(str_split_fixed(instruction,'',nchar(instruction)))[,1]
  current_wp = starting_wp
  for (i in 1:length(instruction_array)){
    target = instruction_array[i]
    print(target)
    moves = move_bot(current_wp = current_wp,
                     instruction = target,
                     pattern = pattern)
    print(moves)
    move_count = move_count + moves
    print(move_count)
    current_wp = target
  }
  return(move_count)
}

# Test
30 == bot_sequence(starting_wp = 'r', instruction = 'vbgyor', pattern = pattern)
11 == bot_sequence(starting_wp = 'r', instruction = 'roygbv', pattern = pattern)
35 == bot_sequence(starting_wp = 'r', instruction = 'vvvvvv', pattern = pattern)

# Data
live = readr::read_file(here::here('data','02A_live.txt'))

bot_sequence(starting_wp = 'r', instruction = live, pattern = pattern)

# Correct - Gold Star


  