library(tidyverse)
library(igraph)

input <- read_lines("6-data_test.txt")

edgedata <- input |>
  map(\(x) {
    parts <- str_split_1(x, "-")
    from <- parts[1]
    to <- str_split_1(parts[2], ",")
    to |>
      map(\(y) {
        tibble("from" = from, "to" = y)
      })
  }) |>
  list_flatten() |>
  list_rbind()

lightgrid <- edgedata |> graph_from_data_frame(directed = F)
lightgrid |> graph_center()

layout <- lightgrid |> layout_on_grid(dim=2) 
plot(lightgrid, layout = layout)