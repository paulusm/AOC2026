library(tidyverse)

input <- read_lines("4-data_test.txt")

input |> map(\(x){
  countInstructions(x)
})

countInstructions <- function(barcode){
  i <- 1
  lb <- nchar(barcode)
  while(i <= lb){
     
  }
}


countInstructionsOld <- function(barcode){
  i <- 1
  lb <- nchar(barcode)
  while(i < lb + 1){
    fragment <- str_sub(barcode, 1, i)
    fragmentPadded <- paste0(str_dup(fragment, floor(lb / i)), str_sub(fragment, 1, lb %% i))
    #print(paste("fragment ", fragment, "padded to" ,fragmentPadded))
    matchfrag <- str_match(barcode, fragmentPadded)
    if(!is.na(matchfrag)){
      return(i)
    }
    else{
      i <- i + 1
    }
  }
  return(-1)
}
