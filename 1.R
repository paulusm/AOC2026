library(tidyverse)

data <- read_lines(file="1-data.txt")
counts <- tibble(id = data) |> group_by(id) |> summarise(n = n())
counts |> slice_max(n, n=3) |> select(id) |> pluck(1) |> as.numeric() |> prod() |> print()
counts |> slice_min(n, n=3) |> select(id) |> pluck(1) |> as.numeric() |> prod() |> print()