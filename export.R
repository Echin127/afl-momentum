library(torp)
library(dplyr)

# ---- Settings (same as the plotting script) ----
half_life    <- 240
smoothness   <- 0.1
threat_scale <- 0.064
gain_scale   <- 1.29
full_weight  <- 71

# ---- Load the data ----
# Downloads the first time only (about 500 MB), then reads the saved copy
if (!file.exists("pbp_position.rds")) {
  download <- load_pbp(2021:2026, rounds = 0:29,
                       columns = c("match_id", "display_order", "period", "period_seconds",
                                   "team_id_mdl", "home_team_id", "home_team_name",
                                   "away_team_name", "goal_x", "y", "venue_length",
                                   "home_points", "away_points"))
  saveRDS(download, "pbp_position.rds")
}
pbp_position <- readRDS("pbp_position.rds")
dir.create("data", showWarnings = FALSE)

# official final scores, because the play by play can miss late ones
results <- load_results(2021:2026) |>
  select(match_id, round_name, venue_name, home_score, away_score)

# split into one table per match, which is much faster than filtering each time
all_matches <- split(pbp_position, pbp_position$match_id)
index <- data.frame()

for (id in names(all_matches)) {

  match <- all_matches[[id]] |>
    filter(period <= 4) |>
    arrange(display_order)

  # quarter start times
  q_len   <- tapply(match$period_seconds, match$period, max)
  q_start <- unname(c(0, cumsum(q_len)))

  # skip matches with a quarter missing
  if (length(q_len) < 4) {
    print(paste("Skipped", id))
    next
  }

  events <- match |>
    filter(!is.na(goal_x), !is.na(y)) |>
    mutate(
      match_seconds = period_seconds + q_start[period],
      dist_attack = sqrt(goal_x^2 + y^2),
      dist_defend = sqrt((venue_length - goal_x)^2 + y^2),
      position = (dist_defend - dist_attack) / 2,
      position = if_else(team_id_mdl == home_team_id, position, -position),
      total_points = home_points + away_points,
      restart = period != lag(period, default = 0) |
        total_points != lag(total_points, default = 0),
      gain = if_else(restart, 0, position - lag(position, default = 0)),
      threat = exp(-dist_attack / 40),
      threat = if_else(team_id_mdl == home_team_id, threat, -threat)
    )

  # one row every 20 seconds
  times <- data.frame(seconds = seq(0, max(events$match_seconds), by = 20))
  times$momentum <- 0
  times$margin   <- 0

  for (i in 1:nrow(times)) {
    now     <- times$seconds[i]
    quarter <- findInterval(now, q_start[1:4])
    so_far  <- events$match_seconds <= now
    past    <- so_far & events$period == quarter

    if (any(so_far)) {
      last <- max(which(so_far))
      times$margin[i] <- events$home_points[last] - events$away_points[last]
    }

    if (any(past)) {
      weight <- 0.5 ^ ((now - events$match_seconds[past]) / half_life)
      avg_threat <- sum(events$threat[past] * weight) / sum(weight)
      avg_gain   <- sum(events$gain[past] * weight) / sum(weight)
      build_up   <- min(1, sum(weight) / full_weight)
      times$momentum[i] <- build_up * (0.5 * avg_threat / threat_scale +
                                         0.5 * avg_gain / gain_scale)
    }
  }

  fit <- loess(momentum ~ seconds, data = times, span = smoothness)
  times$momentum <- round(predict(fit), 3)

  # one small file per match
  write.csv(times, paste0("data/", id, ".csv"), row.names = FALSE)

  # one row per match for the search box
  index <- bind_rows(index, data.frame(
    match_id = id,
    season = as.numeric(substr(id, 5, 8)),
    round  = as.numeric(substr(id, 12, 13)),
    home   = match$home_team_name[1],
    away   = match$away_team_name[1],
    q2 = q_start[2], q3 = q_start[3], q4 = q_start[4], end = q_start[5]
  ))
}

index <- left_join(index, results, by = "match_id")
write.csv(index, "data/matches.csv", row.names = FALSE)
