library(tidyverse)

input <- read_lines("3-data_test.txt")
matrix_dim <- nchar(input[1])
grid <- input |> str_flatten() |> str_split_1("") ==
  "#" |>
    matrix(nrow = matrix_dim, ncol = matrix_dim)
