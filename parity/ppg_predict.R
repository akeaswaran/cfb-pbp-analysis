library(cfbfastR)
library(dplyr)

set.seed(2018)

data_dir <- file.path("./data")
if (!dir.exists(data_dir)) dir.create(data_dir)

recent_dir <- file.path("./data", Sys.Date())
if (!dir.exists(recent_dir)) dir.create(recent_dir)

### data pulls
data_schedules <- cfbfastR::load_cfb_schedules(2014:2026)
valid_games <- data_schedules %>%
    dplyr::filter(
        season_type == "regular"
        & home_division == "fbs"
        & away_division == "fbs"
        & !is.na(home_points)
        & !is.na(away_points)
        & week <= 15
        & season != 2020
    ) %>%
    dplyr::select(-playoff)

data_pbp_raw <- cfbfastR::load_cfb_pbp(2014:2026)
data_pbp = data_pbp_raw %>%
    dplyr::inner_join(valid_games %>% dplyr::select(game_id), by = "game_id") %>%
    dplyr::mutate(
        scrimmage_play = (rush == 1) | (pass == 1),
        success = dplyr::case_when(
            down == 1 ~ yards_gained >= (0.5 * distance),
            down == 2 ~ yards_gained >= (0.7 * distance),
            down %in% c(3,4) ~ yards_gained >= distance,
            .default = F
        ),
        pos_team_id = dplyr::case_when(
            pos_team == home ~ home_team_id,
            pos_team == away ~ away_team_id
        ),
        pos_team_id = as.integer(pos_team_id)
    ) %>%
    dplyr::group_by(game_id, pos_team_id) %>%
    dplyr::summarize(
        success_plays = sum(success & scrimmage_play, na.rm = T)
    ) %>%
    dplyr::ungroup()

data_weekly_raw <- cfbfastR::load_espn_cfb_adv_team(2014:2026)
data_weekly_sit <- cfbfastR::load_espn_cfb_adv_situational(2014:2026)
data_season_raw <- cfbfastR::load_cfb_ratings(2014:2026)

budget_data <- read.csv("./data/athletic_nil_budgets_cleaned.csv")

data_season <- data_season_raw %>%
    dplyr::left_join(budget_data %>% dplyr::select(season, team_id, budget_mid), by = c("season", "team_id")) %>%
    dplyr::group_by(season) %>%
    dplyr::mutate(
        net_pctl = dplyr::ntile(adj_net, 100),
        net_tier = dplyr::case_when(
            net_pctl <= 25 ~ "Bottom",
            net_pctl >= 75 ~ "Top",
            .default = "Mid"
        )
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(
        season,
        team_id,
        budget_mid,
        adj_net,
        net_pctl,
        net_tier
    )





valid_team_games = valid_games %>%
    dplyr::mutate(
        home_winner = home_points > away_points,
        away_winner = home_points < away_points,
        home_point_diff = home_points - away_points,
        away_point_diff = away_points - home_points
    ) %>%
    dplyr::inner_join(data_season %>% dplyr::select(season, team_id, home_tier = net_tier, home_pctl = net_pctl, home_budget = budget_mid), by = c("season", "home_id" = "team_id")) %>%
    dplyr::inner_join(data_season %>% dplyr::select(season, team_id, away_tier = net_tier, away_pctl = net_pctl, away_budget = budget_mid), by = c("season", "away_id" = "team_id")) %>%
    dplyr::mutate(
        matchup_quality = dplyr::case_when(
            home_tier == away_tier ~ "Equal",
            home_tier != away_tier ~ "Unequal",
        ),
        matchup_quality_pctl = dplyr::case_when(
            home_pctl >= 75 & away_pctl >= 75 ~ "Equal",
            home_pctl >= 50 & away_pctl >= 50 & home_pctl < 75 & away_pctl < 75 ~ "Equal",
            home_pctl >= 25 & away_pctl >= 25 & home_pctl < 50 & away_pctl < 50 ~ "Equal",
            home_pctl >= 0 & away_pctl >= 0 & home_pctl < 25 & away_pctl < 25 ~ "Equal",
            .default = "Unequal"
        ),
        budget_matchup = dplyr::case_when(
            abs(home_budget - away_budget) >= 20 ~ "$20M+",
            abs(home_budget - away_budget) >= 15 ~ "$15M+",
            abs(home_budget - away_budget) >= 10 ~ "$10M+",
            abs(home_budget - away_budget) >= 5 ~ "$5M+",
            .default = "Even"
        )
    ) %>%
    nflreadr::clean_homeaway() %>%
    dplyr::mutate(
        team_group = dplyr::case_when(
            season >= 2024 & (team_conference %in% c("ACC", "SEC", "Big Ten", "Big 12") | team %in% c("Notre Dame")) ~ "P4/5",
            season < 2024 & (team_conference %in% c("ACC", "SEC", "Big Ten", "Big 12", "Pac-12") | team %in% c("Notre Dame")) ~ "P4/5",
            season >= 2024 ~ "G5/6",
            .default = "G5/6"
        )
    )


### Predictiveness analysis

data_weekly <- data_weekly_raw %>%
    dplyr::select(
        game_id,
        season,
        week,

        pos_team_id,
        pos_team,

        EPA_overall_offense,
        scrimmage_plays,
        total_off_yards,
    ) %>%
    dplyr::inner_join(data_weekly_sit %>% dplyr::select(game_id, pos_team_id, EPA_success_offense = EPA_success), by = c("game_id", "pos_team_id")) %>%
    dplyr::inner_join(data_pbp %>% dplyr::select(game_id, pos_team_id, success_offense = success_plays), by = c("game_id", "pos_team_id")) %>%
    dplyr::group_by(game_id) %>%
    dplyr::mutate(
        success_defense = dplyr::if_else(dplyr::row_number() == 1, dplyr::cur_data()$success_offense[2], dplyr::cur_data()$success_offense[1]),
        EPA_success_defense = dplyr::if_else(dplyr::row_number() == 1, dplyr::cur_data()$EPA_success_offense[2], dplyr::cur_data()$EPA_success_offense[1]),
        EPA_overall_defense = dplyr::if_else(dplyr::row_number() == 1, dplyr::cur_data()$EPA_overall_offense[2], dplyr::cur_data()$EPA_overall_offense[1]),
        scrimmage_plays_defense = dplyr::if_else(dplyr::row_number() == 1, dplyr::cur_data()$scrimmage_plays[2], dplyr::cur_data()$scrimmage_plays[1]),
        total_def_yards = dplyr::if_else(dplyr::row_number() == 1, dplyr::cur_data()$total_off_yards[2], dplyr::cur_data()$total_off_yards[1])
    ) %>%
    dplyr::ungroup() %>%
    dplyr::inner_join(
        valid_team_games %>%
            dplyr::select(game_id, team_id, team_conference, team_group, matchup_quality, matchup_quality_pctl, team_budget, opponent_budget, budget_matchup, team_tier, opponent_tier, conference_game, team_points, opponent_points),
        by = c("game_id", "pos_team_id" = "team_id")
    ) %>%
    dplyr::group_by(season, pos_team_id) %>%
    dplyr::arrange(week) %>%
    dplyr::mutate(
        sample_week = dplyr::row_number(),
        actual_week = dplyr::row_number()
    ) %>%
    dplyr::ungroup() %>%
    dplyr::filter(sample_week <= 12) %>%
    dplyr::select(
        game_id,
        season,
        sample_week,
        actual_week,

        conference_game,

        team_id = pos_team_id,
        team_name = pos_team,
        team_conference,
        team_group,
        team_tier,
        team_budget,
        opponent_budget,

        matchup_quality,
        matchup_quality_pctl,
        budget_matchup,

        team_total_EPA = EPA_overall_offense,
        team_success_plays = success_offense,
        team_EPA_success_plays = EPA_success_offense,
        team_scrimmage_plays = scrimmage_plays,
        team_total_yards = total_off_yards,

        opponent_total_EPA = EPA_overall_defense,
        opponent_success_plays = success_defense,
        opponent_EPA_success_plays = EPA_success_defense,
        opponent_total_yards = total_def_yards,
        opponent_scrimmage_plays = scrimmage_plays_defense,

        team_points,
        opponent_points,
    )

data_weekly %>% saveRDS(file = file.path(recent_dir, "/data_weekly.RDS"))

data_weekly <- readRDS(file.path(recent_dir, "/data_weekly.RDS"))

# shuffled_resampled_weekly = data_weekly %>%
#     dplyr::mutate(sample_index = 0)

shuffled_resampled_weekly = data_weekly %>%
    dplyr::group_by(season, team_id) %>%
    dplyr::group_map(function(df, y) {
        purrr::map(
            seq_len(50),
            ~ df %>%
                dplyr::mutate(
                    sample_week = sample(sample_week),
                    sample_index = .x
                ),
            .progress = T
        ) %>%
            purrr::list_rbind() %>%
            cbind(y)
    }) %>%
    purrr::list_rbind()

data_shuffled = shuffled_resampled_weekly %>%
    dplyr::group_by(sample_index, season, team_id) %>%
    dplyr::arrange(sample_week) %>%
    dplyr::mutate(
        # state
        team_winner = team_points > opponent_points,
        team_total_weeks = max(sample_week),
        team_total_wins = cumsum(team_winner),
        team_total_points = cumsum(team_points),
        opponent_total_points = cumsum(opponent_points),

        # metrics
        TEPA_margin = cumsum(team_total_EPA) - cumsum(opponent_total_EPA),
        EPAplay_margin = (cumsum(team_total_EPA) / cumsum(team_scrimmage_plays)) - (cumsum(opponent_total_EPA) / cumsum(opponent_scrimmage_plays)),
        success_margin = (cumsum(team_success_plays) / cumsum(team_scrimmage_plays)) - (cumsum(opponent_success_plays) / cumsum(opponent_scrimmage_plays)),
        EPAsuccess_margin = (cumsum(team_EPA_success_plays) / cumsum(team_scrimmage_plays)) - (cumsum(opponent_EPA_success_plays) / cumsum(opponent_scrimmage_plays)),
        yardsplay_margin = (cumsum(team_total_yards) / cumsum(team_scrimmage_plays)) - (cumsum(opponent_total_yards) / cumsum(opponent_scrimmage_plays)),
        pointsgame_margin = (team_total_points / sample_week) - (opponent_total_points / sample_week),
        points_ratio = team_total_points / (opponent_total_points + team_total_points),
        EPAsuccess_ratio = team_EPA_success_plays / (opponent_EPA_success_plays + team_EPA_success_plays),
        success_ratio = team_success_plays / (opponent_success_plays + team_success_plays),
        team_win_pct = team_total_wins / sample_week,

        # future metrics
        team_future_weeks = team_total_weeks - sample_week,
        team_future_wins = sum(team_winner) - team_total_wins,
        team_future_total_points = sum(team_points) - team_total_points,
        opponent_future_total_points = sum(opponent_points) - opponent_total_points,

        team_future_win_pct = team_future_wins / team_future_weeks,
        team_future_pointsgame_margin = (team_future_total_points / team_future_weeks) - (opponent_future_total_points / team_future_weeks),
        team_future_pts_ratio = team_future_total_points / (team_future_total_points + opponent_future_total_points),

        dplyr::across(c(team_future_win_pct, team_future_pts_ratio, team_future_pointsgame_margin), ~ dplyr::if_else(is.na(.x) | is.nan(.x) | is.infinite(.x), 0, .x)),
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(
        season,
        sample_week,

        team_id,
        team_name,
        team_conference,
        team_group,
        team_tier,
        matchup_quality,
        matchup_quality_pctl,
        budget_matchup,

        # metrics
        TEPA_margin,
        EPAplay_margin,
        EPAsuccess_margin,
        success_margin,
        yardsplay_margin,
        pointsgame_margin,
        points_ratio,
        EPAsuccess_ratio,
        success_ratio,
        team_win_pct,

        # targets
        team_future_pointsgame_margin,
        team_future_pts_ratio,
        team_future_win_pct
    )


metrics = c(
    "TEPA_margin",
    "EPAplay_margin",
    "EPAsuccess_margin",
    "success_margin",
    "yardsplay_margin",
    "pointsgame_margin",
    "EPAsuccess_ratio",
    "success_ratio",
    "points_ratio",
    "team_win_pct"
)
targets = c(
    # "team_future_pointsgame_margin",
    # "team_future_pts_ratio",
    "team_future_win_pct"
)
combinations = tidyr::crossing(metrics, targets)

generate_corr = function(data, y, x) {
    tryCatch({
        return(summary(lm(as.formula(paste0(y," ~ ", x)), data=data))$r.squared)
    }, error = function(e) {
        print(e)
        return(NA_real_)
    })
}

summary_info = purrr::map2(
    combinations$metrics,
    combinations$targets,
    function(.x, .y) {
        data_shuffled %>%
            dplyr::group_by(sample_week) %>%
            dplyr::summarize(
                corr = generate_corr(dplyr::cur_data(), .x, .y)
            ) %>%
            dplyr::ungroup() %>%
            dplyr::mutate(
                metric = .x,
                target = .y
            )
    }
) %>% purrr::list_rbind() %>%
    dplyr::mutate(
        metric_title = dplyr::case_when(
            metric == "EPAplay_margin" ~ "EPA/Play Margin",
            metric == "TEPA_margin" ~ "Total EPA Margin",
            metric == "pointsgame_margin" ~ "Pts/Game Margin",
            metric == "points_ratio" ~ "Pts Ratio",
            metric == "EPAsuccess_ratio" ~ "EPA Success Ratio",
            metric == "success_ratio" ~ "Success Ratio",
            metric == "yardsplay_margin" ~ "Yds/Play Margin",
            metric == "team_win_pct" ~ "Win %",
            metric == "EPAsuccess_margin" ~ "EPA Success % Margin",
            metric == "success_margin" ~ "Success % Margin"
        ),
        target_title = dplyr::case_when(
            target == "team_future_pointsgame_margin" ~ "Future Pts/Game Margin",
            target == "team_future_pts_ratio" ~ "Future Points Ratio",
            target == "team_future_win_pct" ~ "Future Win %"
        )
    )

# overall
overall = summary_info %>%
    dplyr::group_by(metric_title, target) %>%
    dplyr::mutate(max_corr = max(corr)) %>%
    dplyr::ungroup() %>%
    dplyr::filter(target == "team_future_win_pct") %>%
    ggplot2::ggplot(ggplot2::aes(x = sample_week, y = corr, color = metric_title)) +
    ggplot2::geom_hline(ggplot2::aes(yintercept = max_corr, group = metric_title, color = metric_title), linetype = "dashed", alpha = 0.5, linewidth = 0.5) +
    ggplot2::geom_line() +
    ggplot2::lims(y = c(0, 1)) +
    ggplot2::scale_x_continuous(breaks = 1:12) +
    hrbrthemes::theme_modern_rc() +
    ggplot2::theme(
        plot.title.position = 'plot',
        plot.title = ggplot2::element_text(face = 'bold'),
        strip.text = ggplot2::element_text(color = "white"),
        axis.title.y = ggtext::element_markdown()
    ) +
    ggplot2::labs(
        title = paste0('Predicting Future Win % using Past Performance'),
        subtitle = "FBS vs FBS games only, 2014-2026 (minus 2020 COVID season).",
        caption = "Data from cfbfastR, ESPN, and collegefootballdata.com, resampled 50 times per team-season. Chart created by Akshay Easwaran (@akeaswaran.me).",
        x = 'Game Week',
        y = 'Coefficient of Determination (R<sup>2</sup>)',
        color = "Metric"
    )

conference_info = purrr::map2(
    combinations$metrics,
    combinations$targets,
    function(.x, .y) {
        data_shuffled %>%
            dplyr::group_by(sample_week, team_conference) %>%
            dplyr::summarize(
                corr = generate_corr(dplyr::cur_data(), .x, .y)
            ) %>%
            dplyr::ungroup() %>%
            dplyr::mutate(
                metric = .x,
                target = .y
            )
    }
) %>% purrr::list_rbind() %>%
    dplyr::mutate(
        metric_title = dplyr::case_when(
            metric == "EPAplay_margin" ~ "EPA/Play Margin",
            metric == "TEPA_margin" ~ "Total EPA Margin",
            metric == "pointsgame_margin" ~ "Pts/Game Margin",
            metric == "points_ratio" ~ "Pts Ratio",
            metric == "EPAsuccess_ratio" ~ "EPA Success Ratio",
            metric == "success_ratio" ~ "Success Ratio",
            metric == "yardsplay_margin" ~ "Yds/Play Margin",
            metric == "team_win_pct" ~ "Win %",
            metric == "EPAsuccess_margin" ~ "EPA Success % Margin",
            metric == "success_margin" ~ "Success % Margin"
        ),
        target_title = dplyr::case_when(
            target == "team_future_pointsgame_margin" ~ "Future Pts/Game Margin",
            target == "team_future_pts_ratio" ~ "Future Points Ratio",
            target == "team_future_win_pct" ~ "Future Win %"
        )
    )

# by conference
by_conference = conference_info %>%
    dplyr::group_by(metric_title, target, team_conference) %>%
    dplyr::mutate(max_corr = max(corr)) %>%
    dplyr::ungroup() %>%
    dplyr::filter(target == "team_future_win_pct" & metric == "pointsgame_margin") %>%
    ggplot2::ggplot(ggplot2::aes(x = sample_week, y = corr, color = team_conference)) +
    ggplot2::geom_hline(ggplot2::aes(yintercept = max_corr, group = team_conference, color = team_conference), linetype = "dashed", alpha = 0.5, linewidth = 0.5) +
    ggplot2::geom_line() +
    ggplot2::lims(y = c(0, 1)) +
    ggplot2::scale_x_continuous(breaks = 1:12) +
    hrbrthemes::theme_modern_rc() +
    ggplot2::theme(
        plot.title.position = 'plot',
        plot.title = ggplot2::element_text(face = 'bold'),
        strip.text = ggplot2::element_text(color = "white"),
        axis.title.y = ggtext::element_markdown()
    ) +
    ggplot2::labs(
        title = "Past PPG Margin is more predictive of Future Win % in some conferences over others.",
        subtitle = "FBS vs FBS games only, 2014-2026 (minus 2020 COVID season).",
        caption = "Data from cfbfastR, ESPN, and collegefootballdata.com, resampled 50 times per team-season. Chart created by Akshay Easwaran (@akeaswaran.me).",
        x = 'Game Week',
        y = 'Coefficient of Determination (R<sup>2</sup>)',
        color = "Conference"
    )

# by grouping
grouping_info = purrr::map2(
    combinations$metrics,
    combinations$targets,
    function(.x, .y) {
        data_shuffled %>%
            dplyr::group_by(sample_week, team_group) %>%
            dplyr::summarize(
                corr = generate_corr(dplyr::cur_data(), .x, .y)
            ) %>%
            dplyr::ungroup() %>%
            dplyr::mutate(
                metric = .x,
                target = .y
            )
    }
) %>% purrr::list_rbind() %>%
    dplyr::mutate(
        metric_title = dplyr::case_when(
            metric == "EPAplay_margin" ~ "EPA/Play Margin",
            metric == "TEPA_margin" ~ "Total EPA Margin",
            metric == "pointsgame_margin" ~ "Pts/Game Margin",
            metric == "points_ratio" ~ "Pts Ratio",
            metric == "EPAsuccess_ratio" ~ "EPA Success Ratio",
            metric == "success_ratio" ~ "Success Ratio",
            metric == "yardsplay_margin" ~ "Yds/Play Margin",
            metric == "team_win_pct" ~ "Win %",
            metric == "EPAsuccess_margin" ~ "EPA Success % Margin",
            metric == "success_margin" ~ "Success % Margin"
        ),
        target_title = dplyr::case_when(
            target == "team_future_pointsgame_margin" ~ "Future Pts/Game Margin",
            target == "team_future_pts_ratio" ~ "Future Points Ratio",
            target == "team_future_win_pct" ~ "Future Win %"
        )
    )

by_grouping = grouping_info %>%
    dplyr::group_by(metric_title, target, team_group) %>%
    dplyr::mutate(max_corr = max(corr)) %>%
    dplyr::ungroup() %>%
    dplyr::filter(target == "team_future_win_pct" & metric == "pointsgame_margin") %>%
    ggplot2::ggplot(ggplot2::aes(x = sample_week, y = corr, color = team_group, group = team_group)) +
    ggplot2::geom_hline(ggplot2::aes(yintercept = max_corr, group = team_group, color = team_group), linetype = "dashed", alpha = 0.5, linewidth = 0.5) +
    ggplot2::geom_line() +
    ggplot2::lims(y = c(0, 1)) +
    ggplot2::scale_x_continuous(breaks = 1:12) +
    hrbrthemes::theme_modern_rc() +
    ggplot2::theme(
        plot.title.position = 'plot',
        plot.title = ggplot2::element_text(face = 'bold'),
        strip.text = ggplot2::element_text(color = "white"),
        axis.title.y = ggtext::element_markdown()
    ) +
    ggplot2::labs(
        title = "Past PPG Margin is slightly more predictive of Future Win % for P4 conferences.",
        subtitle = "FBS vs FBS games only, 2014-2026 (minus 2020 COVID season).",
        caption = "Data from cfbfastR, ESPN, and collegefootballdata.com, resampled 50 times per team-season. Chart created by Akshay Easwaran (@akeaswaran.me).",
        x = 'Game Week',
        y = 'Coefficient of Determination (R<sup>2</sup>)',
        color = "Grouping"
    )


quality_info = purrr::map2(
    combinations$metrics,
    combinations$targets,
    function(.x, .y) {
        data_shuffled %>%
            dplyr::group_by(sample_week, matchup_quality_pctl) %>%
            dplyr::summarize(
                count = dplyr::n(),
                corr = generate_corr(dplyr::cur_data(), .x, .y)
            ) %>%
            dplyr::ungroup() %>%
            dplyr::mutate(
                metric = .x,
                target = .y
            )
    }
) %>% purrr::list_rbind() %>%
    dplyr::mutate(
        metric_title = dplyr::case_when(
            metric == "EPAplay_margin" ~ "EPA/Play Margin",
            metric == "TEPA_margin" ~ "Total EPA Margin",
            metric == "pointsgame_margin" ~ "Pts/Game Margin",
            metric == "points_ratio" ~ "Pts Ratio",
            metric == "EPAsuccess_ratio" ~ "EPA Success Ratio",
            metric == "success_ratio" ~ "Success Ratio",
            metric == "yardsplay_margin" ~ "Yds/Play Margin",
            metric == "team_win_pct" ~ "Win %",
            metric == "EPAsuccess_margin" ~ "EPA Success % Margin",
            metric == "success_margin" ~ "Success % Margin"
        ),
        target_title = dplyr::case_when(
            target == "team_future_pointsgame_margin" ~ "Future Pts/Game Margin",
            target == "team_future_pts_ratio" ~ "Future Points Ratio",
            target == "team_future_win_pct" ~ "Future Win %"
        )
    )

by_quality = quality_info %>%
    dplyr::mutate(
        quality_title = paste0(matchup_quality_pctl, " Matchups")
    ) %>%
    dplyr::filter(target == "team_future_win_pct") %>%
    dplyr::group_by(metric_title, target, quality_title) %>%
    dplyr::mutate(max_corr = max(corr)) %>%
    dplyr::ungroup() %>%
    ggplot2::ggplot(ggplot2::aes(x = sample_week, y = corr, group = metric_title, color = metric_title)) +
    ggplot2::geom_hline(ggplot2::aes(yintercept = max_corr, group = metric_title, color = metric_title), linetype = "dashed", alpha = 0.5, linewidth = 0.5) +
    ggplot2::geom_line() +
    ggplot2::facet_wrap(vars(quality_title)) +
    ggplot2::lims(y = c(0, 1)) +
    ggplot2::scale_x_continuous(breaks = 1:12) +
    hrbrthemes::theme_modern_rc() +
    ggplot2::theme(
        plot.title.position = 'plot',
        plot.title = ggplot2::element_text(face = 'bold'),
        strip.text = ggplot2::element_text(color = "white"),
        axis.title.y = ggtext::element_markdown()
    ) +
    ggplot2::labs(
        title = "Past performance is just as predictive of Future Win % when matchups are not even.",
        subtitle = "FBS vs FBS games only, 2014-2026 (minus 2020 COVID season).",
        caption = "Data from cfbfastR, ESPN, and collegefootballdata.com, resampled 50 times per team-season. Opponent quality determined by season-level Adj EPA/Play from GameOnPaper.com.  Chart created by Akshay Easwaran (@akeaswaran.me).",
        x = 'Game Week',
        y = 'Coefficient of Determination (R<sup>2</sup>)',
        color = "Metric"
    )


budget_info = purrr::map2(
    combinations$metrics,
    combinations$targets,
    function(.x, .y) {
        data_shuffled %>%
            dplyr::filter(!is.na(budget_matchup)) %>%
            dplyr::group_by(sample_week, budget_matchup) %>%
            dplyr::summarize(
                count = dplyr::n(),
                corr = generate_corr(dplyr::cur_data(), .x, .y)
            ) %>%
            dplyr::ungroup() %>%
            dplyr::mutate(
                metric = .x,
                target = .y
            )
    }
) %>% purrr::list_rbind() %>%
    dplyr::mutate(
        metric_title = dplyr::case_when(
            metric == "EPAplay_margin" ~ "EPA/Play Margin",
            metric == "TEPA_margin" ~ "Total EPA Margin",
            metric == "pointsgame_margin" ~ "Pts/Game Margin",
            metric == "points_ratio" ~ "Pts Ratio",
            metric == "EPAsuccess_ratio" ~ "EPA Success Ratio",
            metric == "success_ratio" ~ "Success Ratio",
            metric == "yardsplay_margin" ~ "Yds/Play Margin",
            metric == "team_win_pct" ~ "Win %",
            metric == "EPAsuccess_margin" ~ "EPA Success % Margin",
            metric == "success_margin" ~ "Success % Margin"
        ),
        target_title = dplyr::case_when(
            target == "team_future_pointsgame_margin" ~ "Future Pts/Game Margin",
            target == "team_future_pts_ratio" ~ "Future Points Ratio",
            target == "team_future_win_pct" ~ "Future Win %"
        )
    )

by_budget = budget_info %>%
    dplyr::filter(target == "team_future_win_pct") %>%
    dplyr::mutate(
        budget_matchup = dplyr::case_when(
            budget_matchup == "Even" ~ "<$5M",
            .default = budget_matchup
        ),
        budget_matchup = paste0("Gap: ", budget_matchup),
        budget_matchup = factor(budget_matchup, levels = c("Gap: <$5M", "Gap: $5M+", "Gap: $10M+","Gap: $15M+", "Gap: $20M+"))
    ) %>%
    dplyr::group_by(metric_title, target, budget_matchup) %>%
    dplyr::mutate(max_corr = max(corr)) %>%
    dplyr::ungroup() %>%
    ggplot2::ggplot(ggplot2::aes(x = sample_week, y = corr, group = metric_title, color = metric_title)) +
    ggplot2::geom_hline(ggplot2::aes(yintercept = max_corr, group = metric_title, color = metric_title), linetype = "dashed", alpha = 0.5, linewidth = 0.5) +
    ggplot2::geom_line() +
    ggplot2::facet_wrap(vars(budget_matchup)) +
    ggplot2::lims(y = c(0, 1)) +
    ggplot2::scale_x_continuous(breaks = 1:12) +
    hrbrthemes::theme_modern_rc() +
    ggplot2::theme(
        plot.title.position = 'plot',
        plot.title = ggplot2::element_text(face = 'bold'),
        strip.text = ggplot2::element_text(color = "white"),
        axis.title.y = ggtext::element_markdown()
    ) +
    ggplot2::labs(
        title = "NIL budget gaps have mixed effects on predicting future performance.",
        subtitle = "Power 4 games only, 2026.",
        caption = "Data from cfbfastR, ESPN, and collegefootballdata.com, resampled 50 times per team-season. Budget information from The Athletic. Chart created by Akshay Easwaran (@akeaswaran.me).",
        x = 'Game Week',
        y = 'Coefficient of Determination (R<sup>2</sup>)',
        color = "Metric"
    )

purrr::walk2(
    c("summary", "conference", "grouping", "quality", "budget"),
    c(overall, by_conference, by_grouping, by_quality, by_budget),
    function (title, plot) {
        ggplot2::ggsave(
            plot = plot,
            device = "png",
            path = paste0("/Users/akeaswaran/Documents/Websites/akeaswaran.github.io/src/assets/images/cfb-mls-parity/", Sys.Date()),
            filename = paste0(title, ".png"),
            width = 16,
            height = 9,
            units = "in"
        )
    },
    .progress = T
)
