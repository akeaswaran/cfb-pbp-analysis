library(cfbfastR)
library(dplyr)

set.seed(2018)

data_schedules = cfbfastR::load_cfb_schedules(2014:2026)
data_weekly_raw <- cfbfastR::load_espn_cfb_adv_team(2014:2026)


valid_games = data_schedules %>%
    dplyr::filter(
        season_type == "regular"
        & home_division == "fbs"
        & away_division == "fbs"
        & season != 2020
        & !is.na(home_points)
        & !is.na(away_points)
        & week <= 15
    ) %>%
    dplyr::select(-playoff)

valid_team_games = valid_games %>%
    dplyr::mutate(
        home_winner = home_points > away_points,
        away_winner = home_points < away_points,
        home_point_diff = home_points - away_points,
        away_point_diff = away_points - home_points
    ) %>%
    nflreadr::clean_homeaway()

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
    dplyr::group_by(game_id) %>%
    dplyr::mutate(
        EPA_overall_defense = dplyr::if_else(dplyr::row_number() == 1, dplyr::cur_data()$EPA_overall_offense[2], dplyr::cur_data()$EPA_overall_offense[1]),
        scrimmage_plays_defense = dplyr::if_else(dplyr::row_number() == 1, dplyr::cur_data()$scrimmage_plays[2], dplyr::cur_data()$scrimmage_plays[1]),
        total_def_yards = dplyr::if_else(dplyr::row_number() == 1, dplyr::cur_data()$total_off_yards[2], dplyr::cur_data()$total_off_yards[1])
    ) %>%
    dplyr::ungroup() %>%
    dplyr::inner_join(
        valid_team_games %>%
            dplyr::select(game_id, team_id, team_conference, conference_game, team_points, opponent_points),
        by = c("game_id", "pos_team_id" = "team_id")
    ) %>%
    dplyr::select(
        game_id,
        season,
        # actual_week = week,
        conference_game,

        team_id = pos_team_id,
        team_name = pos_team,
        team_conference,

        team_total_EPA = EPA_overall_offense,
        team_scrimmage_plays = scrimmage_plays,
        team_total_yards = total_off_yards,

        opponent_total_EPA = EPA_overall_defense,
        opponent_total_yards = total_def_yards,
        opponent_scrimmage_plays = scrimmage_plays_defense,

        team_points,
        opponent_points,
    )

shuffle_resampled_weekly <- purrr::map(
    seq_len(1000),
    ~ data_weekly %>%
        dplyr::group_by(season, team_id) %>%
        dplyr::slice_sample(prop = 1.0) %>%
        dplyr::mutate(
            sample_season = .x,
            season_week = dplyr::row_number()
        ) %>%
        dplyr::ungroup(),
) %>% purrr::list_rbind()


data_shuffled = shuffle_resampled_weekly %>%
    dplyr::group_by(sample_season) %>%
    dplyr::mutate(
        max_week = max(season_week)
    ) %>%
    dplyr::group_by(sample_season, team_id) %>%
    dplyr::arrange(season_week) %>%
    dplyr::mutate(
        # metrics
        TEPA_margin = cumsum(team_total_EPA) - cumsum(opponent_total_EPA),
        EPAplay_margin = (cumsum(team_total_EPA) / cumsum(team_scrimmage_plays)) - (cumsum(opponent_total_EPA) / cumsum(opponent_scrimmage_plays)),
        yardsplay_margin = (cumsum(team_total_yards) / cumsum(team_scrimmage_plays)) - (cumsum(opponent_total_yards) / cumsum(opponent_scrimmage_plays)),

        team_total_points = cumsum(team_points),
        opponent_total_points = cumsum(opponent_points),
        point_margin = team_total_points - opponent_total_points,
        avg_point_margin = point_margin / dplyr::n(),

        # future metrics
        team_winner = team_points > opponent_points,
        team_total_weeks = dplyr::n(),
        team_total_wins = cumsum(team_winner),
        team_future_weeks = team_total_weeks - season_week,
        team_future_wins = sum(team_winner) - team_total_wins,
        team_future_win_pct = team_future_wins / team_future_weeks,
        team_future_total_points = sum(team_points) - cumsum(team_points),
        opponent_future_total_points = sum(opponent_points) - cumsum(opponent_points),
        team_future_pts_diff = team_future_total_points - opponent_future_total_points,
        team_future_pts_ratio = team_future_total_points / (team_future_total_points + opponent_future_total_points),

        # team_through_conference_week = cumsum(conference_game),
        # team_total_conference_weeks = sum(conference_game),
        # team_total_conference_wins = cumsum(team_winner & conference_game),
        # team_future_conference_weeks = team_total_conference_weeks - team_through_conference_week,
        # team_future_conference_wins = sum(team_winner & conference_game) - team_total_conference_wins,
        #
        #
        # team_future_conference_win_pct = team_future_conference_wins / team_future_conference_weeks,
        # team_future_conference_total_points = sum(team_points & conference_game) - cumsum(team_points & conference_game),
        # opponent_future_conference_total_points = sum(opponent_points & conference_game) - cumsum(opponent_points & conference_game),
        # team_future_conference_pts_diff = team_future_conference_total_points - opponent_future_conference_total_points,
        # team_future_conference_pts_ratio = team_future_conference_total_points / (team_future_conference_total_points + opponent_future_conference_total_points),
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(
        sample_season,
        season_week,

        team_id,
        team_name,
        team_conference,

        # metrics
        TEPA_margin,
        EPAplay_margin,
        yardsplay_margin,
        avg_point_margin,

        # targets
        team_future_pts_diff,
        team_future_pts_ratio,
        team_future_win_pct
    )

metrics = c(
    "TEPA_margin",
    "EPAplay_margin",
    "yardsplay_margin",
    "avg_point_margin"
)
targets = c(
    "team_future_pts_diff",
    "team_future_pts_ratio",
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
            dplyr::group_by(season_week) %>%
            dplyr::summarize(
                corr = generate_corr(dplyr::cur_data(), .x, .y)
            ) %>%
            dplyr::ungroup() %>%
            dplyr::mutate(
                metric = .x,
                target = .y
            )
    }
) %>% purrr::list_rbind()

summary_info %>%
    dplyr::mutate(
        metric_title = dplyr::case_when(
            metric == "EPAplay_margin" ~ "EPA/Play",
            metric == "TEPA_margin" ~ "Total EPA",
            metric == "avg_point_margin" ~ "Pts/Game",
            metric == "yardsplay_margin" ~ "Yds/Play"
            # metric == "netadjepa" ~ "Adj EPA/Play"
        ),
        target_title = dplyr::case_when(
            target == "team_future_pts_diff" ~ "Future Point Differential",
            target == "team_future_pts_ratio" ~ "Future Points Ratio",
            target == "team_future_win_pct" ~ "Future Win %"
        )
    ) %>%
    ggplot2::ggplot(ggplot2::aes(x = season_week, y = corr, color = metric_title)) +
    ggplot2::facet_wrap(vars(target_title)) +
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
        title = paste0('Predicting Future Success using Past Performance'),
        subtitle = "FBS vs FBS games only, 2014-2026 (minus 2020 COVID season).",
        caption = "Data from cfbfastR, ESPN, and collegefootballdata.com. Chart created by Akshay Easwaran (@akeaswaran.me).",
        x = 'Game Week',
        y = 'Coefficient of Determination (R<sup>2</sup>)',
        color = "Metric Differential"
    )

# result = data_weekly %>%
#     dplyr::filter(through_week <= 12 & season != 2020) %>%
#     dplyr::group_by(season, through_week) %>%
#     dplyr::mutate(
#         week_min_valid_games = min(valid_games),
#     ) %>%
#     dplyr::ungroup() %>%
#     dplyr::mutate(
#         net_adj_epa = dplyr::if_else(week_min_valid_games < 2, NA_real_, net_adj_epa)
#     ) %>%
#     dplyr::select(
#         season,
#         team_id,
#         pos_team,
#         division,
#         conference,
#         through_week,
#
#         TEPAmargin_weekly = TEPA_margin,
#         EPAplaymargin_weekly = EPAplay_margin,
#
#         netadjepa_weekly = net_adj_epa
#     ) %>%
#     dplyr::left_join(
#         data_final,
#         by = c("season", "team_id", "through_week")
#     ) %>%
#     dplyr::group_by(season, team_id) %>%
#     dplyr::arrange(through_week) %>%
#     dplyr::mutate(
#         dplyr::across(c(future_team_total_points, future_opponent_total_points, future_team_pts_diff, future_team_pts_ratio), ~ dplyr::if_else(is.na(.x), 0, .x)),
#         dplyr::across(c(future_team_pts_diff, future_team_pts_ratio, future_team_win_pct), ~ dplyr::if_else(is.na(.x), dplyr::lag(.x), .x))
#     ) %>%
#     dplyr::ungroup() %>%
#     tidyr::pivot_longer(
#         cols = dplyr::contains("_weekly") | dplyr::contains("_final"),
#         names_sep = "_",
#         names_to = c("metric", "period")
#     ) %>%
#     tidyr::pivot_wider(names_from = period, values_from = value) %>%
#     dplyr::mutate(
#         metric_title = dplyr::case_when(
#             metric == "EPAplaymargin" ~ "EPA/Play",
#             metric == "TEPAmargin" ~ "Total EPA",
#             metric == "netadjepa" ~ "Adj EPA/Play"
#         )
#     )




plot_group <- function(df, grouping_cols, y_col) {
    facetable = setdiff(grouping_cols, c("through_week", "metric_title"))


    base = df %>%
        dplyr::group_by_at(grouping_cols) %>%
        dplyr::summarise(
            corr_diff = generate_corr(dplyr::cur_data(), "future_team_pts_diff", "weekly"),
            corr_ratio = generate_corr(dplyr::cur_data(), "future_team_pts_ratio", "weekly"),
            corr_pct = generate_corr(dplyr::cur_data(), "future_team_win_pct", "weekly"),
        ) %>%
        dplyr::ungroup() %>%
        ggplot2::ggplot(ggplot2::aes(x = through_week, y = !!sym(y_col), color = metric_title))

    if (length(facetable) > 0) {
        base = base + ggplot2::facet_wrap(vars(!!sym(facetable)))
    }

    title = "Point Differential"
    if (y_col == "corr_ratio") {
        title = "Point Ratio"
    }

    if (y_col == "corr_pct") {
        title = "Win %"
    }

    base = base +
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
            title = paste0('Predicting Future ', title),
            subtitle = "FBS vs FBS games only, 2014-2026 (minus 2020 COVID season).",
            caption = "Data from cfbfastR, ESPN, and collegefootballdata.com. Chart created by Akshay Easwaran (@akeaswaran.me).",
            x = 'Game Week',
            y = 'Coefficient of Determination (R<sup>2</sup>)',
            color = "Metric Differential"
        )
    return(base)
}


for (outp in c("corr_ratio", "corr_diff", "corr_pct")) {
    # overall
    ggplot2::ggsave(
        plot = plot_group(result, c("through_week", "metric_title"), outp),
        device = "png",
        path = paste0("./results/",Sys.Date()),
        filename = paste0(paste("overall",outp, sep="-"), ".png"),
        width = 16,
        height = 9,
        # dpi = 200,
        units = "in"
    )

    # # by conference
    ggplot2::ggsave(
        plot = plot_group(result, c("through_week", "conference", "metric_title"), outp),
        device = "png",
        path = paste0("./results/",Sys.Date()),
        filename = paste0(paste("conference",outp, sep="-"), ".png"),
        width = 16,
        height = 9,
        # dpi = 200,
        units = "in"
    )

    # # by grouping
    ggplot2::ggsave(
        plot = (
            result %>%
                dplyr::mutate(
                    group = dplyr::case_when(
                        season >= 2024 & (conference %in% c("ACC", "SEC", "Big Ten", "Big 12") | pos_team %in% c("Notre Dame")) ~ "P4/5",
                        season < 2024 & (conference %in% c("ACC", "SEC", "Big Ten", "Big 12", "Pac-12") | pos_team %in% c("Notre Dame")) ~ "P4/5",
                        season >= 2024 ~ "G5/6",
                        .default = "G5/6"
                    )
                ) %>%
                plot_group(c("through_week", "group", "metric_title"), outp)
        ),
        device = "png",
        path = paste0("./results/",Sys.Date()),
        filename = paste0(paste("grouping",outp, sep="-"), ".png"),
        width = 16,
        height = 9,
        # dpi = 200,
        units = "in"
    )
}
