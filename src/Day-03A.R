# Day-03A.R
# Counting Squares

# Four corners makes a square

# Sandbox
tree = "#"
ground = '.'

map = matrix(0,5,5)
print(map)
matrix[1]
for (m in seq(1,25,2)){
  map[m] = '#'
  }
map

min_side = 2
max_side = min(dim(map))

for (s in min_side:max_side){
  print(paste('Side is',s,sep=" "))
}

s = 3
for (r in 1:(dim(map)[1]-s+1)){
  for (c in 1:(dim(map)[2]-s+1)){
    tryCatch(
      {print(paste('Row, Col: ',r,c,sep=','))
        if (map[r,c] == '#' & 
          map[r+s-1,c] == '#' & 
          map[r,c+s-1] == '#' & 
          map[r+s-1,c+s-1] == '#'){
            print('square!')
          }
        }, error = function(msg){
          message("toobig")
          return(NA)}
    ) 
    }
}

# Functions

find_squares<-function(map,side){
  count <- 0
  s <- side
  for (r in 1:(dim(map)[1]-s+1)){
    for (c in 1:(dim(map)[2]-s+1)){
      tryCatch(
        {print(paste('Row, Col: ',r,c,sep=','))
          if (map[r,c] == '#' & 
              map[r+s-1,c] == '#' & 
              map[r,c+s-1] == '#' & 
              map[r+s-1,c+s-1] == '#'){
            print('square!')
            count <- count+1
          }
        }, error = function(msg){
          message("toobig")
          return(NA)}
      ) 
    }
  }
  return(count)
}

find_all_squares<-function(map){
  count = 0
  min_side = 2
  max_side <- min(dim(map))
  for (s in min_side:max_side){
    print(paste('Side is',s,sep=" "))
    this_size = find_squares(map,s)
    count = count + this_size
  }
  return(count)
}

# Test

find_squares(map,side=5)
find_all_squares(map)

map = rbind(c('#','#','#','#','#'),c('#','#','#','#','#'),c('#','#','#','#','#'),c('#','#','#','#','#'),c('#','#','#','#','#'))
find_all_squares(map) == 30

# Data

library(stringr)

each_char <- function(combo_string){
  return(str_split_fixed(combo_string,'',nchar(combo_string)))
}

live = read.delim2(here::here('data','03A_live.txt'), header=FALSE)
live_map = apply(live,1,each_char)
find_all_squares(live_map)

# Correct - Gold Star

