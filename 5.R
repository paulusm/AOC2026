library(tidyverse)
library(gtools)

input <- read_lines("5-data_test.txt")

ops <- input |> str_split_1(" ")

presses <- permutations(length(ops), 3, ops ) 

doOp <- function(tot, opp){
   opp <- op |> str_replace("[") |> str_replace("]")
   oppType <- str_match(opp,"([//*///]?)([0-9]->[0-9]|[0-9]|oct|bksp)") 
   case_when (
     
   )
}

presses |> as_tibble() |>  pmap(\(V1, V2, V3){
     doOp(0, V1) |> doOp(V2) |> doOp(V3)
})
