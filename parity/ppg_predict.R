library(cfbfastR)
library(dplyr)

set.seed(2018)

data_weekly <- cfbfastR::load_cfb_team_summaries_weekly(2014:2026)
data_final_raw <- cfbfastR::load_cfb_schedules(2014:2026)

data_final <- data_final_raw %>%
    dplyr::filter(
        season_type == "regular"
        & home_division == "fbs"
        & away_division == "fbs"
        & season != 2020
        & !is.na(home_points)
        & !is.na(away_points)
    ) %>%
    dplyr::mutate(
        home_winner = home_points > away_points,
        away_winner = home_points < away_points,
    ) %>%
    dplyr::select(-playoff) %>%
    nflreadr::clean_homeaway() %>%
    dplyr::group_by(season, team_id) %>%
    dplyr::mutate(
        through_week = dplyr::row_number(),
        total_weeks = dplyr::n(),
        total_wins = cumsum(team_winner),

        future_weeks = total_weeks - through_week,
        future_wins = sum(team_winner) - total_wins,
        future_team_win_pct = future_wins / future_weeks,
        future_team_total_points = sum(team_points) - cumsum(team_points),
        future_opponent_total_points = sum(opponent_points) - cumsum(opponent_points),
        future_team_pts_diff = future_team_total_points - future_opponent_total_points,
        future_team_pts_ratio = future_team_total_points / (future_team_total_points + future_opponent_total_points),
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(season, team_id, through_week, dplyr::starts_with("future_"))


result = data_weekly %>%
    dplyr::filter(through_week <= 12 & season != 2020) %>%
    dplyr::group_by(season, through_week) %>%
    dplyr::mutate(
        week_min_valid_games = min(valid_games),
    ) %>%
    dplyr::ungroup() %>%
    dplyr::mutate(
        net_adj_epa = dplyr::if_else(week_min_valid_games < 2, NA_real_, net_adj_epa)
    ) %>%
    dplyr::select(
        season,
        team_id,
        pos_team,
        division,
        conference,
        through_week,

        TEPAmargin_weekly = TEPA_margin,
        EPAplaymargin_weekly = EPAplay_margin,

        netadjepa_weekly = net_adj_epa
    ) %>%
    dplyr::left_join(
        data_final,
        by = c("season", "team_id", "through_week")
    ) %>%
    dplyr::group_by(season, team_id) %>%
    dplyr::arrange(through_week) %>%
    dplyr::mutate(
        dplyr::across(c(future_team_total_points, future_opponent_total_points, future_team_pts_diff, future_team_pts_ratio), ~ dplyr::if_else(is.na(.x), 0, .x)),
        dplyr::across(c(future_team_pts_diff, future_team_pts_ratio, future_team_win_pct), ~ dplyr::if_else(is.na(.x), dplyr::lag(.x), .x))
    ) %>%
    dplyr::ungroup() %>%
    tidyr::pivot_longer(
        cols = dplyr::contains("_weekly") | dplyr::contains("_final"),
        names_sep = "_",
        names_to = c("metric", "period")
    ) %>%
    tidyr::pivot_wider(names_from = period, values_from = value) %>%
    dplyr::mutate(
        metric_title = dplyr::case_when(
            metric == "EPAplaymargin" ~ "EPA/Play",
            metric == "TEPAmargin" ~ "Total EPA",
            metric == "netadjepa" ~ "Adj EPA/Play"
        )
    )


generate_corr = function(data, y, x) {
    tryCatch({
        return(summary(lm(as.formula(paste0(y," ~ ", x)), data=data))$r.squared)
    }, error = function(e) {
        print(e)
        return(NA_real_)
    })
}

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
        path = "./",
        filename = paste0(paste(Sys.Date(),"overall",outp, sep="-"), ".png"),
        width = 16,
        height = 9,
        # dpi = 200,
        units = "in"
    )

    # # by conference
    ggplot2::ggsave(
        plot = plot_group(result, c("through_week", "conference", "metric_title"), outp),
        device = "png",
        path = "./",
        filename = paste0(paste(Sys.Date(),"conference",outp, sep="-"), ".png"),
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
        path = "./",
        filename = paste0(paste(Sys.Date(),"grouping",outp, sep="-"), ".png"),
        width = 16,
        height = 9,
        # dpi = 200,
        units = "in"
    )
}
