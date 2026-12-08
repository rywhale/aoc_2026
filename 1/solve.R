input <- readLines("1/input.txt")

freq <- input |> 
  table() |> 
  sort() |> 
  names() |> 
  as.numeric()

pt1 <- freq |> 
  tail(3) |> 
  prod()

message("Part 1 solution is: ", pt1)

pt2 <- freq |> 
  head(3) |> 
  prod()

message("Part 2 solution is: ", pt2)