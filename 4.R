library(tidyverse)

input <- read_lines("4-data_test.txt")


countInstructions <- function(barcode){
  i <- 2
  lb <- nchar(barcode)
  barcode <- str_replace_all(barcode,"\\?",".")
  while(i <= lb){
    matchingParts <- str_match_all(barcode, str_sub(barcode,1,i))
    print(str_sub(barcode, (length(matchingParts[[1]]) * i) ))
    if (nchar(str_flatten(matchingParts[[1]]))==lb ){
      return(i)
    }
    else{
      i <- i + 1
    }
  }
  return(0)
}


input |> map(\(x){
  if(length(str_match_all(x, "\\?")[[1]]) > nchar(x) - 2)
    {
      1
    }
    else{
      countInstructions(x)
    }
}) #|> reduce(sum)


