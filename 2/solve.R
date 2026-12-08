library(stringr)
library(dplyr)

calc_dist <- function(start, end, map) {
  start_pos <- which(map == start)
  end_pos <- which(map == end)

  if (start_pos < end_pos) {
    return(end_pos - start_pos)
  }

  end_pos + (length(map) - start_pos)
}

input <- readLines("2/input.txt") |>
  str_split_1("")

input <- append(input, "r", after = 0)

map <- "roygbv" |>
  str_split_1("")

# Part 1
pt1 <- 0

for(i in 2:length(input)){
  pt1 <- pt1 + calc_dist(
    start = input[[i - 1]],
    end = input[[i]],
    map = map
  )
}

message("Part 1 solution is: ", pt1)

# Part 2
dist_lookup <- map |>
  purrr::map_df(
    \(start){
      tibble(
        start = start,
        end = map
      ) |>
        rowwise() |>
        mutate(
          dist = calc_dist(start, end, map)
        )
    }
  )

new_path <- input[[1]]
remaining <- input[2:length(input)]

pt2 <- 0
for(i in 2:length(input)){
  
  relev_dist <- dist_lookup |> 
    filter(
      start == new_path[[i - 1]],
      end %in% remaining
    ) |> 
    arrange(desc(dist)) |> 
    head(1)
  
  chosen_end <- relev_dist$end
  pt2 <- pt2 + relev_dist$dist
  new_path <- append(new_path, chosen_end)
  remaining <- remaining[-min(which(remaining == chosen_end))]
}

message("Part 2 solution is: ", pt2)
