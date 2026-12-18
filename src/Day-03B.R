# Day-03A.R
# Counting ROTATED Squares



# Part 2

# Any rotation square

# sandbox dataset

v1 = c(1,1)
v2 = c(2,5)
trees = data.frame(rbind(v1,v2))
colnames(trees) = c('row','col')

drow = trees[2,]$row - trees[1,]$row
dcol = trees[2,]$col - trees[1,]$col

trees[3,]$row <- trees[2,]$row+dcol
trees[3,]$col <- trees[2,]$col-drow

drow = trees[3,]$row - trees[2,]$row
dcol = trees[3,]$col - trees[2,]$col

trees[4,]$row <- trees[3,]$row+dcol
trees[4,]$col <- trees[3,]$col-drow

trees

# Function

find_next_vertex <- function(v1,v2){
  # where v1 = row,col coordinates
  trees = data.frame(rbind(v1,v2))
  colnames(trees) = c('row','col')
  
  drow = trees[2,]$row - trees[1,]$row
  dcol = trees[2,]$col - trees[1,]$col
  trees[3,]$row <- trees[2,]$row+dcol
  trees[3,]$col <- trees[2,]$col-drow
  return(as.numeric(as.vector(trees[3,])))
}

# Check function

find_next_vertex(v1,v2)
v3 <-find_next_vertex(v1,v2)

# Live

library(dplyr)
library(ggplot2)
library(reshape2)
library(stringr)

# Data

each_char <- function(combo_string){
  return(str_split_fixed(combo_string,'',nchar(combo_string)))
}

live = read.delim2(here::here('data','03A_live.txt'), header=FALSE)
live_map = apply(live,1,each_char)
find_all_squares(live_map)

# get tree locations
trees<- data.frame(which(live_map=='#', arr.ind=TRUE))
colnames(trees) = c('row','col')
# sort by row, then column
trees<- trees %>% arrange(col) %>% arrange(row)
# plot
maxy = dim(live_map)[1]
trees$x = trees$col
trees$y = maxy - trees$row
m <- ggplot(trees, aes(x=x,y=y))+
  geom_point(shape=17,color='green')+
  theme_void()+
  theme(aspect.ratio=1)
plot(m)

# Get ready to count & log vertices

squares_count = 0
squares_df = data.frame()

# Quit when there are fewer than 4 points
for (t in 1:(dim(trees)[1]-3)){   
  
  v1 = as.numeric(as.vector(trees[t,]))
  remain <- trees[(t+1):dim(trees)[1],]
  
  # Quit when there are fewer than 3 points to match against
  for (r in 1:(dim(remain)[1]-2)){
    v2 = as.numeric(as.vector(remain[r,]))
    
    # Proceed only if the second vertex is within one 90degree clockwise rotation
    if (v2[2]<=v1[2]){next}
    else{
      v3 <- find_next_vertex(v1,v2)
      
      # Proceed if third vertex sits within the bounds of the map and is a tree
      if (v3[1]>dim(live_map)[1] | v3[1]<=0){next}
      else if (v3[2]>dim(live_map)[2] | v3[2]<=0){next}
      else if (live_map[v3[1],v3[2]]=='.'){next}
      else{  
        v4 <- find_next_vertex(v2,v3) 
        
        #Proceed if fourth vertex sits within the bounds of the map and is a tree 
        if (v4[1]>dim(live_map)[1] | v4[1]<=0){next}
        if (v4[2]>dim(live_map)[2] | v4[2]<=0){next}
        if (live_map[v4[1],v4[2]]=='.'){next}
          else{
          #print("square!")
          squares_count = squares_count + 1
          print(paste("square! ", squares_count))
          allfour<-cbind(v1[1],v1[2],v2[1],v2[2],v3[1],v3[2],v4[1],v4[2])
          squares_df<-rbind(squares_df,allfour)
          } # close v4 loop
        } # close v3 loop
      } # close v2 loop
    } # close v1-v2 pair
   #closes the remain loop
}

print(paste('Total squares, any rotation:',squares_count))

# Prepare squares data frame
squares_df<- cbind(index = 1:nrow(squares_df), squares_df)
colnames(squares_df)=c('index','v1r','v1c','v2r','v2c','v3r','v3c','v4r','v4c')
long<-melt(squares_df,id.vars='index') 
long$variable = as.character(long$variable)
long$vert = str_sub(long$variable,1,2)
long$ax = str_sub(long$variable,nchar(long$variable),nchar(long$variable))
poly_df <- dcast(long, index+vert~ax) 
poly_df$x <- poly_df$c
poly_df$y = maxy - poly_df$r
poly_df$index<-as.factor(poly_df$index)

# Plot 
plot(m) + 
  geom_polygon(data = poly_df, aes(x=x,y=y, color=index), fill=NA) +
  theme(legend.position='none') +
  geom_point(data=trees,aes(x=x,y=y),shape=17,color='green')

# CORRECT - gold star


