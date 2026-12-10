library(tidyverse)
library(gtools)
library(mirai)

input <- read_lines("5-data_test.txt")

daemons(4)

ops <- input |> str_split_1(" ")

#pt1 presses <- permutations(length(ops), 3, ops, repeats.allowed=T)

presses <- permutations(length(ops), length(ops), ops, repeats.allowed=T) |> as_tibble()

doOp <- function(tot, oppRaw) {

   returnSafe <- function(retval, original = tot){
    if (retval > 9999){
         return (tot)
    }
    else{
        return(retval)
    }
   }

   opp <- oppRaw |> stringr::str_replace_all("[\\[\\]]", "")
   #oppType <- str_match(opp, "([//*///]?)([0-9]->[0-9]|[0-9]|oct|bksp)")
   if(nchar(opp) == 1){
      return(returnSafe(ifelse(tot == 0,
         as.numeric(opp),
         as.numeric(paste0(as.character(tot), opp))
      )))
    }
    if(nchar(opp) == 2){
        return(returnSafe(floor(eval(parse(
         text = paste0(as.character(tot), opp)
      )))))
    }
    if(nchar(opp) == 3){
        return(returnSafe(as.numeric(paste0(gtools::baseOf(tot, base = 8), collapse=""))))
    }
    if(opp == "bksp"){
        return(returnSafe(ifelse(
         tot < 10,
         0,
         as.numeric(stringr::str_sub(as.character(tot), 1, -2))
        )))
    }
    if (nchar(opp) == 4 & opp != "bskp"){
        return(returnSafe(
        as.numeric(stringr::str_replace_all(
         as.character(tot),
         stringr::str_sub(opp, 1, 1),
         stringr::str_sub(opp, 4, 4)
      ))))
    }
}

presses |>
   pmap(in_parallel(\(V1, V2, V3, V4, V5, V6) {
      doOp(0, V1) |> doOp(V2) |> doOp(V3) |> doOp(V4) |> doOp(V5) |> doOp(V6)
   }, doOp = doOp)) |> unique() |> reduce(sum)


