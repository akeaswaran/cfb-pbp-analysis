# install.packages(c("DescTools", "sdvplotR"))

library(cfbfastR)
library(dplyr)


### Gini
budget_data <- read.csv("./data/athletic_nil_budgets_cleaned.csv")
data_schedules <- cfbfastR::load_cfb_schedules(2001:2026)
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

valid_team_games = valid_games %>%
    dplyr::mutate(
        home_winner = home_points > away_points,
        away_winner = home_points < away_points,
        home_point_diff = home_points - away_points,
        away_point_diff = away_points - home_points
    ) %>%
    nflreadr::clean_homeaway() %>%
    dplyr::left_join(budget_data %>% dplyr::select(season, team_id, team_budget = budget_mid), by = c("season", "team_id")) %>%
    dplyr::mutate(
        team_group = dplyr::case_when(
            (team_conference %in% c("ACC", "SEC", "Big Ten", "Big 12", "Pac-10") | team %in% c("Notre Dame")) ~ "P4/5",
            season < 2024 & (team_conference %in% c("ACC", "SEC", "Big Ten", "Big 12", "Pac-12", "Pac-10") | team %in% c("Notre Dame")) ~ "P4/5",
            season >= 2024 ~ "G5/6",
            .default = "G5/6"
        )
    )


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
        total_losses = total_games - total_wins,
        total_conference_losses = total_conference_games - total_conference_wins
    ) %>%
    dplyr::rename(
        team_name = team
    )


generate_plot <- function(df, smooth = F, group = NULL, title = "(Dis)parity in College Football", y_title = "Gini Coefficient", legend_title = NULL, label_height = 0.32, label_alpha = 1.0, label_line_width = 1.1) {
    if (is.null(group)) {
        aes_mapping = ggplot2::aes(x = season, y = gini, group = "all", color = "all")
    } else {
        aes_mapping = ggplot2::aes(x = season, y = gini, group = !!sym(group), color = !!sym(group))
    }

    p <- df %>%
        dplyr::mutate(season = as.character(season)) %>%
        ggplot2::ggplot(mapping = aes_mapping) +
        ggplot2::scale_x_discrete(breaks = as.character(unique(valid_team_seasons$season))) +
        ggplot2::geom_vline(xintercept = "2012", color = scales::alpha("#366AB9", label_alpha), linewidth = label_line_width, alpha = label_alpha) +
        ggplot2::geom_label(ggplot2::aes(x = "2012", y = label_height, label = "Conf Expansion"), color = scales::alpha("#366AB9", label_alpha), fill = "#1e1e1e", alpha = label_alpha) +
        ggplot2::geom_vline(xintercept = "2014", color = scales::alpha("#B3A369", label_alpha), linewidth = label_line_width, alpha = label_alpha) +
        ggplot2::geom_label(ggplot2::aes(x = "2014", y = label_height, label = "4-team CFP"), color = scales::alpha("#B3A369", label_alpha), fill = "#1e1e1e", alpha = label_alpha) +
        ggplot2::geom_vline(xintercept = "2021", color = scales::alpha("forestgreen", label_alpha), linewidth = label_line_width, alpha = label_alpha) +
        ggplot2::geom_label(ggplot2::aes(x = "2021", y = label_height, label = "NIL"), color = scales::alpha("forestgreen", label_alpha), fill = "#1e1e1e", alpha = label_alpha) +
        ggplot2::geom_vline(xintercept = "2024", color = scales::alpha("#B3A369", label_alpha), linewidth = label_line_width, alpha = label_alpha) +
        ggplot2::geom_label(ggplot2::aes(x = "2024", y = label_height, label = "12-team CFP + Expansion"), color = scales::alpha("#B3A369", label_alpha), fill = scales::alpha("#1e1e1e", label_alpha), alpha = label_alpha) +
        ggplot2::geom_point() +
        ggplot2::geom_line()

    if (smooth) {
        p <- p + ggplot2::geom_smooth(se = F, linetype = "dotted", method = "loess")
    }

    p +
        hrbrthemes::theme_modern_rc() +
        ggplot2::theme(
            plot.title.position = 'plot',
            plot.title = ggplot2::element_text(face = 'bold'),
            strip.text = ggplot2::element_text(color = "white"),
            axis.title.y = ggtext::element_markdown(),
            legend.position = ifelse(is.null(legend_title), "none", "right")
        ) +
        ggplot2::labs(
            title = title,
            subtitle = "FBS vs FBS regular season games only, 2001-2026 (minus 2020 COVID season).",
            caption = "Data from cfbfastR, ESPN, and collegefootballdata.com. Chart created by Akshay Easwaran (@akeaswaran.me).",
            x = 'Season',
            y = y_title,
            color = legend_title
        )
}

valid_team_seasons %>%
    dplyr::group_by(season) %>%
    dplyr::summarise(
        gini = DescTools::Gini(total_wins)
    ) %>%
    dplyr::ungroup() %>%
    generate_plot(smooth = T, title = "Disparity in CFB has dropped in the CFP era.", y_title = "Gini Coefficient of Total Wins", legend_title = NULL, label_height = 0.32)


budget_gini = valid_team_seasons %>%
    dplyr::filter(team_conference != "FBS Independents") %>%
    dplyr::group_by(season, team_conference) %>%
    dplyr::summarise(
        budget_variance = var(team_budget),
        max_budget = max(team_budget),
        median_budget = median(team_budget),
        min_budget = min(team_budget),
        budget_multiple = max(team_budget) / min(team_budget),
        budget_median_multiple = max(team_budget) / median(team_budget),
        wins_gini = DescTools::Gini(total_conference_wins),
        budget_gini = DescTools::Gini(team_budget)
    ) %>%
    dplyr::ungroup()

budget_gini %>%
    ggplot2::ggplot(ggplot2::aes(x = team_conference, y = budget_gini, fill = team_conference, color = team_conference, conference = team_conference)) +
        ggplot2::geom_bar(stat = "identity") +
        ggplot2::geom_hline(yintercept = mean(budget_gini$budget_gini), linetype = "dashed", color = "#e0e0e0") +
        sdvplotR::scale_x_sdv(league = "cfb", size = 50) +
        hrbrthemes::theme_modern_rc() +
        sdvplotR::theme_x_sdv() +
        ggplot2::theme(
            plot.title.position = 'plot',
            plot.title = ggplot2::element_text(face = 'bold'),
            strip.text = ggplot2::element_text(color = "white"),
            axis.title.y = ggtext::element_markdown(),
            legend.position = "none"
        ) +
        ggplot2::labs(
            title = "The Power 4 Conferences are roughly equal in terms of budget disparity.",
            subtitle = "2026 season",
            caption = "Data from The Athletic. Chart created by Akshay Easwaran (@akeaswaran.me).",
            x = NULL,
            y = 'Gini Coefficient of NIL Budget',
            # color = legend_title
        )


# budget_gini %>%
#     ggplot2::ggplot(ggplot2::aes(x = team_conference, y = budget_variance, fill = team_conference, color = team_conference, conference = team_conference)) +
#     ggplot2::geom_bar(stat = "identity") +
#     ggplot2::geom_hline(yintercept = mean(budget_gini$budget_variance), linetype = "dashed", color = "#e0e0e0") +
#     sdvplotR::scale_x_sdv(league = "cfb", size = 50) +
#     hrbrthemes::theme_modern_rc() +
#     sdvplotR::theme_x_sdv() +
#     ggplot2::theme(
#         plot.title.position = 'plot',
#         plot.title = ggplot2::element_text(face = 'bold'),
#         strip.text = ggplot2::element_text(color = "white"),
#         axis.title.y = ggtext::element_markdown(),
#         legend.position = "none"
#     ) +
#     ggplot2::labs(
#         title = "But the two top conferences have a larger spread of budgets.",
#         subtitle = "2026 season",
#         caption = "Data from The Athletic. Chart created by Akshay Easwaran (@akeaswaran.me).",
#         x = NULL,
#         y = 'Budget Variance',
#         # color = legend_title
#     )


budget_medians = valid_team_seasons %>%
    dplyr::filter(team_conference != "FBS Independents") %>%
    dplyr::group_by(team_conference) %>%
    dplyr::summarise(
        team_budget = median(team_budget)
    ) %>%
    dplyr::ungroup()


valid_team_seasons %>%
    dplyr::filter(team_conference != "FBS Independents") %>%
    ggplot2::ggplot(ggplot2::aes(x = team_conference, y = team_budget, fill = team_conference, team = team_name, conference = team_conference)) +
    # ggbeeswarm::geom_quasirandom() +
    sdvplotR::geom_sdv_logos(league = "cfb", height = 0.05) +
    sdvplotR::scale_x_sdv(league = "cfb", size = 50) +
    hrbrthemes::theme_modern_rc() +
    sdvplotR::theme_y_sdv() +
    ggplot2::coord_flip() +
    ggplot2::theme(
        plot.title.position = 'plot',
        plot.title = ggplot2::element_text(face = 'bold'),
        strip.text = ggplot2::element_text(color = "white"),
        axis.title.y = ggtext::element_markdown(),
        legend.position = "none"
    ) +
    ggplot2::labs(
        title = "The B1G and the SEC have multiple budget tiers, while the ACC and B12 really just have two.",
        subtitle = "2026 season",
        caption = "Data from The Athletic. Chart created by Akshay Easwaran (@akeaswaran.me).",
        x = NULL,
        y = 'NIL Budget ($, millions)',
        # color = legend_title
    )


# budget_model = lm(wins_gini ~ budget_gini, data=budget_gini)
# f <- summary(budget_model)$fstatistic
# p_val <- pf(f[1],f[2],f[3],lower.tail=F)
# attributes(p_val) <- NULL
#
# budget_gini %>%
#     ggplot2::ggplot(ggplot2::aes(x = budget_gini, y = wins_gini, color = team_conference, group = "all")) +
#     ggplot2::geom_point() +
#     ggplot2::geom_smooth(se = F, linetype = "dotted", method = "lm", color = "#e0e0e0") +
#     ggplot2::annotate("text", x = 0.195, y = 0.29, label = paste0("R^2: ", round(summary(budget_model)$r.squared, 2)), color = "#e0e0e0", parse = T, hjust = 1) +
#     ggplot2::annotate("text", x = 0.195, y = 0.2885, label = paste0("p: ", round(p_val, 5)), color = "#e0e0e0", hjust = 1) +
#     hrbrthemes::theme_modern_rc() +
#     sdvplotR::theme_x_sdv() +
#     ggplot2::theme(
#         plot.title.position = 'plot',
#         plot.title = ggplot2::element_text(face = 'bold'),
#         strip.text = ggplot2::element_text(color = "white"),
#         axis.title.y = ggtext::element_markdown(),
#         # legend.position = "none"
#     ) +
#     ggplot2::labs(
#         # title = "In ",
#         subtitle = "2026 season",
#         caption = "Data from The Athletic. Chart created by Akshay Easwaran (@akeaswaran.me).",
#         x = "Gini Coefficient of NIL Budget",
#         y = 'Gini Coefficient of Conference Wins',
#         color = "Conference"
#     )

# valid_team_seasons %>%
#     dplyr::group_by(season, team_conference) %>%
#     dplyr::summarise(
#         gini = DescTools::Gini(total_wins)
#     ) %>%
#     dplyr::ungroup() %>%
#     dplyr::filter(
#         team_conference %in% c("Pac-10", "Pac-12", "ACC", "Big Ten", "SEC", "Big 12")
#     ) %>%
#     dplyr::mutate(
#         team_conference = dplyr::case_when(
#             team_conference == "Pac-10" ~ "Pac-12",
#             .default = team_conference
#         ),
#         gini = dplyr::case_when(
#             team_conference == "Pac-12" & season %in% c(2024, 2025, 2026) ~ NA_real_,
#             .default = gini
#         ),
#         season = as.character(season),
#     ) %>%
#     generate_plot(group = "team_conference", smooth = F, y_title = "Gini Coefficient of Total Wins", legend_title = "Conference", label_height = 0.4)
#
#
# valid_team_seasons %>%
#     dplyr::group_by(season, team_conference) %>%
#     dplyr::summarise(
#         gini = DescTools::Gini(total_wins)
#     ) %>%
#     dplyr::ungroup() %>%
#     dplyr::filter(
#         !(team_conference %in% c("Pac-10", "ACC", "Big Ten", "SEC", "Big 12", "FBS Independents"))
#     ) %>%
#     dplyr::mutate(
#         gini = dplyr::case_when(
#             team_conference == "Pac-12" & !(season %in% c(2026)) ~ NA_real_,
#             .default = gini
#         ),
#         season = as.character(season),
#     ) %>%
#     generate_plot(group = "team_conference", smooth = F, y_title = "Gini Coefficient of Total Wins", legend_title = "Conference", label_height = 0.5)


valid_team_seasons %>%
    dplyr::group_by(season, team_group) %>%
    dplyr::summarise(
        gini = DescTools::Gini(total_wins)
    ) %>%
    dplyr::ungroup() %>%
    generate_plot(group = "team_group", title="G6 conferences have generally been more stratified than P4 conferences.", smooth = T, y_title = "Gini Coefficient of Total Wins", legend_title = "Group", label_height = 0.36)

# valid_team_seasons %>%
#     dplyr::filter(team_conference != "FBS Independents") %>%
#     dplyr::group_by(season, team_group) %>%
#     dplyr::summarise(
#         gini = DescTools::Gini(total_conference_wins)
#     ) %>%
#     dplyr::ungroup() %>%
#     generate_plot(group = "team_group", smooth = T, y_title = "Gini Coefficient of Conference Wins", legend_title = "Group", label_height = 0.36)

# valid_team_seasons %>%
#     dplyr::group_by(season, team_conference) %>%
#     dplyr::summarise(
#         gini = DescTools::Gini(total_conference_wins)
#     ) %>%
#     dplyr::ungroup() %>%
#     dplyr::filter(team_conference != "FBS Independents") %>%
#     dplyr::mutate(
#         team_conference = dplyr::case_when(
#             team_conference == "Pac-10" ~ "Pac-12",
#             .default = team_conference
#         ),
#         gini = dplyr::case_when(
#             team_conference == "Pac-12" & season %in% c(2024, 2025) ~ NA_real_,
#             .default = gini
#         ),
#         season = as.character(season),
#     ) %>%
#     generate_plot(group = "team_conference", smooth = F, y_title = "Gini Coefficient of Conference Wins", legend_title = "Conference", label_height = 0.45)

#
# ## plot max R2 vs gini
# conf_data = valid_team_seasons %>%
#     dplyr::filter(season >= 2014) %>%
#     dplyr::group_by(team_conference) %>%
#     dplyr::summarise(
#         gini = DescTools::Gini(total_wins)
#     ) %>%
#     dplyr::ungroup() %>%
#     dplyr::inner_join(
#         conference_info %>%
#             dplyr::filter(target == "team_future_win_pct" & metric == "pointsgame_margin") %>%
#             dplyr::group_by(team_conference) %>%
#             dplyr::summarise(
#                 corr = max(corr)
#             ) %>%
#             dplyr::ungroup(),
#         by = "team_conference"
#     ) %>%
#     dplyr::filter(team_conference != "FBS Independents")
#
# conf_model = lm(corr ~ gini, data = conf_data)
# f <- summary(conf_model)$fstatistic
# p_val <- pf(f[1],f[2],f[3],lower.tail=F)
# attributes(p_val) <- NULL
#
# conf_data %>%
#     ggplot2::ggplot(ggplot2::aes(x = gini, y = corr, color = team_conference, label = team_conference, group = "all")) +
#     ggplot2::geom_point() +
#     ggplot2::geom_text() +
#     ggplot2::geom_smooth(method = "lm") +
#     ggplot2::annotate("text", x = 0.312, y = 0.45, label = paste0("R^2: ", round(summary(conf_model)$r.squared, 2)), color = "#e0e0e0", parse = T, hjust = 1) +
#     ggplot2::annotate("text", x = 0.312, y = 0.440, label = paste0("p: ", round(p_val, 5)), color = "#e0e0e0", hjust = 1) +
#     hrbrthemes::theme_modern_rc() +
#     ggplot2::theme(
#         plot.title.position = 'plot',
#         plot.title = ggplot2::element_text(face = 'bold'),
#         strip.text = ggplot2::element_text(color = "white"),
#         axis.title.y = ggtext::element_markdown(),
#         legend.position = "none"
#     ) +
#     ggplot2::labs(
#         title = "Conference inequality does NOT predict overall team performance...",
#         subtitle = "FBS vs FBS games only, 2014-2026 (minus 2020 COVID season).",
#         caption = "Data from cfbfastR, ESPN, and collegefootballdata.com. Chart created by Akshay Easwaran (@akeaswaran.me).",
#         x = 'Gini Coefficient of Total Wins',
#         y = "Max Coefficient of Determination (R<sup>2</sup>)",
#         # color = legend_title
#     )

# conference wins with R^2
# Apples to Apples if `conference_info` comes from conf_predict.R
conf_data = valid_team_seasons %>%
    dplyr::filter(season >= 2014) %>%
    dplyr::group_by(team_conference) %>%
    dplyr::summarise(
        gini = DescTools::Gini(total_conference_wins)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::inner_join(
        conference_info %>%
            dplyr::filter(target == "team_future_win_pct" & metric == "pointsgame_margin") %>%
            dplyr::group_by(team_conference) %>%
            dplyr::summarise(
                corr = max(corr)
            ) %>%
            dplyr::ungroup(),
        by = "team_conference"
    ) %>%
    dplyr::filter(team_conference != "FBS Independents")

conf_model = lm(corr ~ gini, data = conf_data)
f <- summary(conf_model)$fstatistic
p_val <- pf(f[1],f[2],f[3],lower.tail=F)
attributes(p_val) <- NULL

conf_data %>%
    ggplot2::ggplot(ggplot2::aes(x = gini, y = corr, color = team_conference, label = team_conference, group = "all")) +
    ggplot2::geom_point() +
    ggplot2::geom_text() +
    ggplot2::geom_smooth(method = "lm") +
    ggplot2::annotate("text", x = 0.33, y = 0.45, label = paste0("R^2: ", round(summary(conf_model)$r.squared, 2)), color = "#e0e0e0", parse = T, hjust = 1) +
    ggplot2::annotate("text", x = 0.33, y = 0.440, label = paste0("p: ", round(p_val, 5)), color = "#e0e0e0", hjust = 1) +
    hrbrthemes::theme_modern_rc() +
    ggplot2::theme(
        plot.title.position = 'plot',
        plot.title = ggtext::element_markdown(face = 'bold'),
        strip.text = ggplot2::element_text(color = "white"),
        axis.title.y = ggtext::element_markdown(),
        legend.position = "none"
    ) +
    ggplot2::labs(
        title = "A stratified conference generally leads to a more predictable conference.",
        subtitle = "FBS vs FBS regular season games only, 2014-2026 (minus 2020 COVID season).",
        caption = "Data from cfbfastR, ESPN, and collegefootballdata.com, resampled 50 times per team-season. Chart created by Akshay Easwaran (@akeaswaran.me).",
        x = 'Gini Coefficient of Conference Wins',
        y = "Max Coefficient of Determination (R<sup>2</sup>)",
    )

## budget gini
conf_data = valid_team_seasons %>%
    dplyr::filter(season >= 2026) %>%
    dplyr::group_by(team_conference) %>%
    dplyr::summarise(
        budget_gini = DescTools::Gini(team_budget),
    ) %>%
    dplyr::ungroup() %>%
    dplyr::inner_join(
        conference_info %>%
            dplyr::filter(target == "team_future_win_pct" & metric == "pointsgame_margin") %>%
            dplyr::group_by(team_conference) %>%
            dplyr::summarise(
                corr = max(corr)
            ) %>%
            dplyr::ungroup(),
        by = "team_conference"
    ) %>%
    dplyr::filter(team_conference != "FBS Independents" & !is.na(budget_gini))

conf_model = lm(corr ~ budget_gini, data = conf_data)
f <- summary(conf_model)$fstatistic
p_val <- pf(f[1],f[2],f[3],lower.tail=F)
attributes(p_val) <- NULL

conf_data %>%
    ggplot2::ggplot(ggplot2::aes(x = budget_gini, y = corr, color = team_conference, label = team_conference, group = "all")) +
    ggplot2::geom_point() +
    ggplot2::geom_text() +
    ggplot2::geom_smooth(method = "lm") +
    ggplot2::annotate("text", x = 0.195, y = 0.45, label = paste0("R^2: ", round(summary(conf_model)$r.squared, 2)), color = "#e0e0e0", parse = T, hjust = 1) +
    ggplot2::annotate("text", x = 0.195, y = 0.4375, label = paste0("p: ", round(p_val, 5)), color = "#e0e0e0", hjust = 1) +
    hrbrthemes::theme_modern_rc() +
    ggplot2::theme(
        plot.title.position = 'plot',
        plot.title = ggtext::element_markdown(face = 'bold'),
        strip.text = ggplot2::element_text(color = "white"),
        axis.title.y = ggtext::element_markdown(),
        legend.position = "none"
    ) +
    ggplot2::labs(
        title = "In 2026, budget disparity had a mixed effect on predictiveness.",
        subtitle = "Power 4 games only.",
        caption = "Data from cfbfastR, ESPN, and collegefootballdata.com, resampled 50 times per team-season. Budget information from The Athletic. Chart created by Akshay Easwaran (@akeaswaran.me).",
        x = 'Gini Coefficient of Conference Wins',
        y = "Max Coefficient of Determination (R<sup>2</sup>)",
    )
