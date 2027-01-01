data <- read.csv("./athletic-nil-budgets.csv")
data %>%
    dplyr::mutate(
        school = stringr::str_replace(school, "\\d+$", ""),
        school = stringr::str_replace(school, "\\.$", ""),
        estimated_budget_range = stringr::str_replace(estimated_budget_range, "\\$", ""),
        estimated_budget_range = stringr::str_replace(estimated_budget_range, "M", ""),
    ) %>%
    tidyr::separate_wider_delim(estimated_budget_range, names = c("budget_min", "budget_max"), delim = "-") %>%
    dplyr::mutate(
        dplyr::across(dplyr::starts_with("budget_"), ~ as.integer(.x)),
        budget_mid = (budget_max + budget_min) / 2,
        season = 2026,
        school = dplyr::case_when(
            school == "Pitt" ~ "Pittsburgh",
            stringr::str_detect(school, " St$") ~ stringr::str_replace(school, " St$", " State"),
            .default = school
        )
    ) %>%
    dplyr::left_join(valid_team_games %>% dplyr::distinct(season, team_id, team), by = c("season", "school" = "team")) %>%
    write.csv("./data/athletic_nil_budgets_cleaned.csv", row.names = F)
