library(tidyverse)

input <- read_lines("4-data_test.txt")


makeMatchPattern <- function(barcodeSubstring) {
  return(
    barcodeSubstring |>
      str_replace_all("£", "£*") |>
      str_replace_all("([rgboyv])", "[\\1\\£]?")
  )
}

countInstructions <- function(barcode) {
  i <- 2
  lb <- nchar(barcode)
  barcode <- str_replace_all(barcode, "\\?", "£")
  while (i <= lb) {
    barcodeChunkMatch <- str_match_all(
      barcode,
      makeMatchPattern(str_sub(barcode, 1, i))
    )
    print(paste(
      "Target code",
      barcode,
      "substr length-",
      i,
      "match pattern-",
      makeMatchPattern(str_sub(barcode, 1, i)),
      "full match-",
      str_flatten(barcodeChunkMatch[[1]])
    ))

    if (str_flatten(barcodeChunkMatch[[1]]) == barcode) {
      return(i)
    } else {
      i <- i + 1
    }
  }
  return(0)
}


input |>
  map(\(x) {
    if (length(str_match_all(x, "\\?")[[1]]) > nchar(x) - 2) {
      1
    } else {
      countInstructions(x)
    }
  }) #|> reduce(sum)
