expand_fish <- function(data){
  individual_fish <- data.frame() #empty dataframe to store new entries that we will bind to the dataset 
  for(i in nrow(data)){
    if(data[i,]$Number>1){
      fish <- data[i,]
      school_size <- fish$Number
      fish$Number = 1
      expanded_fish <- df(rep(fish, school_size))
      rbind(expanded_fish,individual_fish)
    }
    else{
      
    }
  }
}


sample_df <- cooked_fish[c(3,18),]

new_sample <- uncount(sample_df, Number)
