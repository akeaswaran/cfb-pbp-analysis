exp_budget = data_weekly %>%
    dplyr::distinct(game_id, .keep_all = T) %>%
    dplyr::filter(!is.na(team_budget) & !is.na(opponent_budget)) %>%
    dplyr::mutate(
        budget_diff = team_budget - opponent_budget,
        team_pts_diff = team_points - opponent_points,
        team_winner = team_pts_diff > 0,
        conf_team_winner = team_winner & conference_game
    )

# budget_pts = lm(team_pts_diff ~ budget_diff, data = exp_budget)
# summary(budget_pts)

budget_wins = lm(team_winner ~ budget_diff, data = exp_budget)
summary(budget_wins)

budget_exp_winner = predict(budget_wins, newdata=exp_budget)
exp_budget = cbind(exp_budget, budget_exp_winner)
exp_budget$exp_winner = exp_budget$budget_exp_winner > 0.5

exp_budget %>%
    dplyr::group_by(team_winner, exp_winner) %>%
    dplyr::summarise(
        count = dplyr::n()
    ) %>%
    dplyr::ungroup()

# budget_conf_wins = lm(conf_team_winner ~ budget_diff, data = exp_budget)
# summary(budget_conf_wins)

valid_team_seasons <- valid_team_games %>%
    dplyr::group_by(season, team_id) %>%
    dplyr::summarize(
        dplyr::across(c(team, team_conference, team_group, team_budget), ~ dplyr::first(.x)),

        total_games = dplyr::n(),
        total_wins = sum(team_winner),
        total_conference_games = sum(conference_game),
        total_conference_wins = sum(team_winner & conference_game)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::mutate(
        total_win_pct = total_wins / total_games,
        conf_win_pct = total_conference_wins / total_conference_games,
        total_losses = total_games - total_wins,
        total_conference_losses = total_conference_games - total_conference_wins
    ) %>%
    dplyr::rename(
        team_name = team
    )

budget_win_pct = lm(total_win_pct ~ team_budget, data = valid_team_seasons %>% dplyr::filter(!is.na(team_budget)))
summary(budget_win_pct)

budget_conf_win_pct = lm(conf_win_pct ~ team_budget, data = valid_team_seasons %>% dplyr::filter(!is.na(team_budget)))
summary(budget_conf_win_pct)

ggplot2::ggplot(valid_team_seasons, ggplot2::aes(x = team_budget, y = total_win_pct, color = team_conference)) +
    ggplot2::geom_point()
