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

elf_code <- function(instruction_sequence){
  instruction_df = data.frame(t(str_split_fixed(instruction_sequence,'',nchar(instruction_sequence)))[,1])
  colnames(instruction_df) = 'instruction'
  elf_cheat_code = data.frame('instruction'=c('r','o','y','g','b','v'),
                              'furthest' = c('1','6','5','4','3','2'))
  instruction_df_cheat = left_join(instruction_df, elf_cheat_code, 'instruction')
  instruction_df_cheat = instruction_df_cheat[order(instruction_df_cheat$furthest),]
  instruction_cheat = paste(instruction_df_cheat$instruction,collapse='')
  return(instruction_cheat)
}

# Test

bot_sequence(starting_wp = 'r', instruction = elf_code('rybryb'), pattern = pattern) == 32

bot_sequence(starting_wp = 'r', instruction = elf_code('vrvbvg'), pattern = pattern) == 33

bot_sequence(starting_wp = 'r', instruction = elf_code('groovyyoyo'), pattern = pattern) == 55

bot_sequence(starting_wp = 'r', instruction = elf_code('roygbvroygbvroygbv'), pattern = pattern) == 103

# Live
bot_sequence(starting_wp = 'r', instruction = elf_code(live), pattern = pattern)

# Correct - Gold star
