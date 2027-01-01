library(cfbfastR)
library(dplyr)


data_dir <- file.path("./data")
if (!dir.exists(data_dir)) dir.create(data_dir)

recent_dir <- file.path("./data", "2026-12-31")
if (!dir.exists(recent_dir)) dir.create(recent_dir)

data_weekly = readRDS(file.path(recent_dir, "data_weekly.RDS"))

# testing
# shuffled_resampled_weekly = data_weekly %>%
#     dplyr::mutate(sample_index = 0) %>%
#     dplyr::filter(conference_game == T) %>%
#     dplyr::group_by(sample_index, season, team_id) %>%
#     dplyr::arrange(sample_week) %>%
#     dplyr::mutate(
#         sample_week = dplyr::row_number()
#     ) %>%
#     dplyr::ungroup()

shuffled_resampled_weekly = data_weekly %>%
    dplyr::filter(conference_game == T & team_conference != "FBS Independents") %>%
    dplyr::group_by(season, team_id) %>%
    dplyr::arrange(sample_week) %>%
    dplyr::mutate(
        sample_week = dplyr::row_number()
    ) %>%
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
        # budget_matchup,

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
    ) %>%
    dplyr::filter(sample_week <= 9)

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
                count = dplyr::n(),
                corr = generate_corr(dplyr::cur_data(), .x, .y)
            ) %>%
            dplyr::ungroup() %>%
            dplyr::mutate(
                metric = .x,
                target = .y
            )
    }
) %>% purrr::list_rbind()

# overall
overall = summary_info %>%
    dplyr::mutate(
        metric_title = dplyr::case_when(
            metric == "EPAplay_margin" ~ "EPA/Play Margin",
            metric == "TEPA_margin" ~ "Total EPA Margin",
            metric == "pointsgame_margin" ~ "PPG Margin",
            metric == "points_ratio" ~ "Pts Ratio",
            metric == "EPAsuccess_ratio" ~ "EPA Success Ratio",
            metric == "success_ratio" ~ "Success Ratio",
            metric == "yardsplay_margin" ~ "Yds/Play Margin",
            metric == "team_win_pct" ~ "Win %",
            metric == "EPAsuccess_margin" ~ "EPA Success % Margin",
            metric == "success_margin" ~ "Success % Margin"
        ),
        # target_title = dplyr::case_when(
        #     target == "team_future_pointsgame_margin" ~ "Future PPG Margin",
        #     target == "team_future_pts_ratio" ~ "Future Points Ratio",
        #     target == "team_future_win_pct" ~ "Future Win %"
        # )
    ) %>%
    dplyr::group_by(metric_title, target) %>%
    dplyr::mutate(max_corr = max(corr)) %>%
    dplyr::ungroup() %>%
    dplyr::filter(target == "team_future_win_pct") %>%
    ggplot2::ggplot(ggplot2::aes(x = sample_week, y = corr, color = metric_title)) +
    ggplot2::geom_hline(ggplot2::aes(yintercept = max_corr, group = metric_title, color = metric_title), linetype = "dashed", alpha = 0.5, linewidth = 0.5) +
    ggplot2::geom_line() +
    ggplot2::lims(y = c(0, 1)) +
    ggplot2::scale_x_continuous(breaks = 1:9) +
    hrbrthemes::theme_modern_rc() +
    ggplot2::theme(
        plot.title.position = 'plot',
        plot.title = ggplot2::element_text(face = 'bold'),
        strip.text = ggplot2::element_text(color = "white"),
        axis.title.y = ggtext::element_markdown()
    ) +
    ggplot2::labs(
        title = paste0('Predicting Future Conf Win % using Past Performance'),
        subtitle = "FBS vs FBS regular season games only, 2014-2026 (minus 2020 COVID season).",
        caption = "Data from cfbfastR, ESPN, and collegefootballdata.com, resampled 50 times per team-season. Chart created by Akshay Easwaran (@akeaswaran.me).",
        x = 'Conf Game Week',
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
                count = dplyr::n(),
                corr = generate_corr(dplyr::cur_data(), .x, .y)
            ) %>%
            dplyr::ungroup() %>%
            dplyr::mutate(
                metric = .x,
                target = .y
            )
    }
) %>% purrr::list_rbind()

# by conference
by_conference = conference_info %>%
    dplyr::mutate(
        metric_title = dplyr::case_when(
            metric == "EPAplay_margin" ~ "EPA/Play Margin",
            metric == "TEPA_margin" ~ "Total EPA Margin",
            metric == "pointsgame_margin" ~ "PPG Margin",
            metric == "points_ratio" ~ "Pts Ratio",
            metric == "EPAsuccess_ratio" ~ "EPA Success Ratio",
            metric == "success_ratio" ~ "Success Ratio",
            metric == "yardsplay_margin" ~ "Yds/Play Margin",
            metric == "team_win_pct" ~ "Win %",
            metric == "EPAsuccess_margin" ~ "EPA Success % Margin",
            metric == "success_margin" ~ "Success % Margin"
        ),
        target_title = dplyr::case_when(
            target == "team_future_pointsgame_margin" ~ "Future PPG Margin",
            target == "team_future_pts_ratio" ~ "Future Points Ratio",
            target == "team_future_win_pct" ~ "Future Win %"
        )
    ) %>%
    dplyr::group_by(metric_title, target, team_conference) %>%
    dplyr::mutate(max_corr = max(corr)) %>%
    dplyr::ungroup() %>%
    dplyr::filter(target == "team_future_win_pct" & metric == "pointsgame_margin" & team_conference != "FBS Independents") %>%
    ggplot2::ggplot(ggplot2::aes(x = sample_week, y = corr, color = team_conference)) +
    ggplot2::geom_hline(ggplot2::aes(yintercept = max_corr, group = team_conference, color = team_conference), linetype = "dashed", alpha = 0.5, linewidth = 0.5) +
    ggplot2::geom_line() +
    ggplot2::lims(y = c(0, 1)) +
    ggplot2::scale_x_continuous(breaks = 1:9) +
    hrbrthemes::theme_modern_rc() +
    ggplot2::theme(
        plot.title.position = 'plot',
        plot.title = ggplot2::element_text(face = 'bold'),
        strip.text = ggplot2::element_text(color = "white"),
        axis.title.y = ggtext::element_markdown()
    ) +
    ggplot2::labs(
        title = "Past PPG Margin is more predictive of Future Conf Win % in some conferences more than others.",
        subtitle = "FBS vs FBS regular season games only, 2014-2026 (minus 2020 COVID season).",
        caption = "Data from cfbfastR, ESPN, and collegefootballdata.com, resampled 50 times per team-season. Chart created by Akshay Easwaran (@akeaswaran.me).",
        x = 'Conf Game Week',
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
) %>% purrr::list_rbind()

by_grouping = grouping_info %>%
    dplyr::mutate(
        metric_title = dplyr::case_when(
            metric == "EPAplay_margin" ~ "EPA/Play Margin",
            metric == "TEPA_margin" ~ "Total EPA Margin",
            metric == "pointsgame_margin" ~ "PPG Margin",
            metric == "points_ratio" ~ "Pts Ratio",
            metric == "EPAsuccess_ratio" ~ "EPA Success Ratio",
            metric == "success_ratio" ~ "Success Ratio",
            metric == "yardsplay_margin" ~ "Yds/Play Margin",
            metric == "team_win_pct" ~ "Win %",
            metric == "EPAsuccess_margin" ~ "EPA Success % Margin",
            metric == "success_margin" ~ "Success % Margin"
        ),
        target_title = dplyr::case_when(
            target == "team_future_pointsgame_margin" ~ "Future PPG Margin",
            target == "team_future_pts_ratio" ~ "Future Points Ratio",
            target == "team_future_win_pct" ~ "Future Win %"
        )
    ) %>%
    dplyr::group_by(metric_title, target, team_group) %>%
    dplyr::mutate(max_corr = max(corr)) %>%
    dplyr::ungroup() %>%
    dplyr::filter(target == "team_future_win_pct" & metric == "pointsgame_margin") %>%
    ggplot2::ggplot(ggplot2::aes(x = sample_week, y = corr, color = team_group, group = team_group)) +
    ggplot2::geom_hline(ggplot2::aes(yintercept = max_corr, group = team_group, color = team_group), linetype = "dashed", alpha = 0.5, linewidth = 0.5) +
    ggplot2::geom_line() +
    ggplot2::lims(y = c(0, 1)) +
    ggplot2::scale_x_continuous(breaks = 1:9) +
    hrbrthemes::theme_modern_rc() +
    ggplot2::theme(
        plot.title.position = 'plot',
        plot.title = ggplot2::element_text(face = 'bold'),
        strip.text = ggplot2::element_text(color = "white"),
        axis.title.y = ggtext::element_markdown()
    ) +
    ggplot2::labs(
        title = "It's hard to predict success in conference play based on past performance.",
        subtitle = "FBS vs FBS regular season games only, 2014-2026 (minus 2020 COVID season).",
        caption = "Data from cfbfastR, ESPN, and collegefootballdata.com, resampled 50 times per team-season. Chart created by Akshay Easwaran (@akeaswaran.me).",
        x = 'Conf Game Week',
        y = 'Coefficient of Determination (R<sup>2</sup>)',
        color = "Grouping"
    )


# quality_info = purrr::map2(
#     combinations$metrics,
#     combinations$targets,
#     function(.x, .y) {
#         data_shuffled %>%
#             dplyr::group_by(sample_week, matchup_quality) %>%
#             dplyr::summarize(
#                 corr = generate_corr(dplyr::cur_data(), .x, .y)
#             ) %>%
#             dplyr::ungroup() %>%
#             dplyr::mutate(
#                 metric = .x,
#                 target = .y
#             )
#     }
# ) %>% purrr::list_rbind()
#
# by_quality = quality_info %>%
#     dplyr::mutate(
#         metric_title = dplyr::case_when(
#             metric == "EPAplay_margin" ~ "EPA/Play Margin",
#             metric == "TEPA_margin" ~ "Total EPA Margin",
#             metric == "pointsgame_margin" ~ "PPG Margin",
#             metric == "points_ratio" ~ "Pts Ratio",
#             metric == "EPAsuccess_ratio" ~ "EPA Success Ratio",
#             metric == "success_ratio" ~ "Success Ratio",
#             metric == "yardsplay_margin" ~ "Yds/Play Margin",
#             metric == "team_win_pct" ~ "Win %",
#             metric == "EPAsuccess_margin" ~ "EPA Success % Margin",
#             metric == "success_margin" ~ "Success % Margin"
#         ),
#         target_title = dplyr::case_when(
#             target == "team_future_pointsgame_margin" ~ "Future PPG Margin",
#             target == "team_future_pts_ratio" ~ "Future Points Ratio",
#             target == "team_future_win_pct" ~ "Future Win %"
#         ),
#         quality_title = paste0(matchup_quality, " Matchups")
#     ) %>%
#     dplyr::filter(target == "team_future_win_pct") %>%
#     dplyr::group_by(metric_title, target, matchup_quality) %>%
#     dplyr::mutate(max_corr = max(corr)) %>%
#     dplyr::ungroup() %>%
#     ggplot2::ggplot(ggplot2::aes(x = sample_week, y = corr, group = metric_title, color = metric_title)) +
#     ggplot2::geom_hline(ggplot2::aes(yintercept = max_corr, group = metric_title, color = metric_title), linetype = "dashed", alpha = 0.5, linewidth = 0.5) +
#     ggplot2::geom_line() +
#     ggplot2::facet_wrap(vars(quality_title)) +
#     ggplot2::lims(y = c(0, 1)) +
#     ggplot2::scale_x_continuous(breaks = 1:12) +
#     hrbrthemes::theme_modern_rc() +
#     ggplot2::theme(
#         plot.title.position = 'plot',
#         plot.title = ggplot2::element_text(face = 'bold'),
#         strip.text = ggplot2::element_text(color = "white"),
#         axis.title.y = ggtext::element_markdown()
#     ) +
#     ggplot2::labs(
#         title = paste0('Predicting Future Conf Win % using Past Performance'),
#         subtitle = "FBS vs FBS games only, 2014-2026 (minus 2020 COVID season).",
#         caption = "Data from cfbfastR, ESPN, and collegefootballdata.com, resampled 50 times per team-season. Chart created by Akshay Easwaran (@akeaswaran.me).",
#         x = 'Conf Game Week',
#         y = 'Coefficient of Determination (R<sup>2</sup>)',
#         color = "Metric"
#     )

# purrr::walk2(
#     c("overall", "conference", "grouping", "quality"),
#     c(overall, by_conference, by_grouping, by_quality),
#     function (title, plot) {
#         ggplot2::ggsave(
#             plot = plot,
#             device = "png",
#             path = paste0("./results/conference/", Sys.Date()),
#             filename = paste0(title, ".png"),
#             width = 16,
#             height = 9,
#             units = "in"
#         )
#     },
#     .progress = T
# )
