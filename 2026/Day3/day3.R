#!/usr/bin/env r

# Titre : day3.R
# Auteur : Tanguy

##############
##  DAY 3  ##
##############

profvis::profvis({
    # Import data ------------------------------------------------------------------

    forest <- readLines(file.path("2026", "Day3", "forest.txt"))

    # Déclaration fonction ---------------------------------------------------------

    format_map <- function(raw_map) {
        map <- raw_map |>
            strsplit(split = "", fixed = TRUE) |>
            do.call(what = rbind)
        return(map)
    }

    solve_day3_part1 <- function(raw_map) {
        map <- format_map(raw_map)
        counting <- 0L
        dimo <- dim(map)[1L]
        for (k in seq_len(nrow(map))) {
            for (j in seq_len(ncol(map))) {
                u_max <- dimo - max(k, j)
                position <- (k - 1L) * dimo + j
                op <- map[position + seq_len(u_max) * (dimo + 1L)]
                adj1 <- map[position + seq_len(u_max)]
                adj2 <- map[position + seq_len(u_max) * dimo]
                counting <- counting +
                    sum(
                        map[position] == "#" &
                            op == adj1 &
                            op == adj2 &
                            op == "#"
                    )
            }
        }
        return(counting)
    }

    solve_day3_part2 <- function(raw_map) {
        map <- format_map(raw_map)
        counting <- 0L
        for (k in seq_len(nrow(map))) {
            for (j in seq_len(ncol(map))) {
                u <- 1L
                while (k + u <= nrow(map) && j + u <= ncol(map)) {
                    c1 <- map[k, j:(j + u - 1L)]
                    c2 <- map[k:(k + u - 1L), j + u]
                    c3 <- map[k + u, (j + u):(j + 1L)]
                    c4 <- map[(k + u):(k + 1L), j]

                    counting <- counting +
                        sum(c1 == c2 & c1 == c3 & c1 == c4 & c1 == "#")
                    u <- u + 1L
                }
            }
        }
        return(counting)
    }

    # Execution --------------------------------------------------------------------

    ## Part 1 ----------------------------------------------------------------------

    solve_day3_part1(forest)

    ## Part 2 ----------------------------------------------------------------------

    solve_day3_part2(forest)
})
