#!/usr/bin/env r

# Titre : day2.R
# Auteur : Tanguy

##############
##  DAY 2  ##
##############

# Import data ------------------------------------------------------------------

waypoints <- readLines(file.path("2026", "Day2", "waypoints.txt"))

# Déclaration fonction ---------------------------------------------------------

format_waypoints <- function(raw_waypoints) {
    data_waypoints <- raw_waypoints |>
        gsub(pattern = "r", replacement = 0L, fixed = TRUE) |>
        gsub(pattern = "o", replacement = 1L, fixed = TRUE) |>
        gsub(pattern = "y", replacement = 2L, fixed = TRUE) |>
        gsub(pattern = "g", replacement = 3L, fixed = TRUE) |>
        gsub(pattern = "b", replacement = 4L, fixed = TRUE) |>
        gsub(pattern = "v", replacement = 5L, fixed = TRUE) |>
        strsplit(split = "", fixed = TRUE) |>
        unlist() |>
        as.integer()
    return(data_waypoints)
}

rearrange_waypoints <- function(data_waypoints) {
    waypoints_0 <- rep(0L, sum(data_waypoints == 0L))
    other_waypoints <- data_waypoints[data_waypoints != 0L]
    return(c(waypoints_0, sort(other_waypoints, decreasing = TRUE)))
}

count_distance <- function(data_waypoints) {
    pos <- 0L
    for (waypoint in data_waypoints) {
        pos <- pos + ((waypoint - pos %% 6L - 1L) %% 6L) + 1L
    }
    return(pos)
}

solve_day2_part1 <- function(raw_waypoints) {
    data_waypoints <- format_waypoints(raw_waypoints)
    distance <- count_distance(data_waypoints)
    return(distance)
}

solve_day2_part2 <- function(raw_waypoints) {
    data_waypoints <- raw_waypoints |>
        format_waypoints() |>
        rearrange_waypoints()
    distance <- count_distance(data_waypoints)
    return(distance)
}


# Execution --------------------------------------------------------------------

## Part 1 ----------------------------------------------------------------------

solve_day2_part1("roygbv")
solve_day2_part1("vbgyor")
solve_day2_part1("vvvvvv")
solve_day2_part1(waypoints)

## Part 2 ----------------------------------------------------------------------

solve_day2_part2("vrvbvg")
solve_day2_part2("groovyyoyo")
solve_day2_part2("roygbvroygbvroygbv")
solve_day2_part2(waypoints)
