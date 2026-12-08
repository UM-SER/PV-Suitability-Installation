library(dplyr)
library(ggplot2)
library(rlang)
library(patchwork)
library(tidyverse)
library(fixest)

df <- read_csv(
  "/Users/XXXXXX/CA_temporal_data.csv",
  col_types = cols(
    GEOID = col_character()
  )
)

# wide -> long / panel
panel <- df %>%
  pivot_longer(
    cols = matches(
      "^(pv_count|avg_price|avg_size|avg_rebate|avg_rebate_ratio)_\\d{4}$"
    ),
    names_to = c(".value", "year"),
    names_pattern = "^(.*)_(\\d{4})$"
  ) %>%
  mutate(
    year = as.integer(year)
  ) %>%
  filter(year >= 2000, year <= 2025) %>%
  arrange(GEOID, year)

panel %>%
  count(GEOID) %>%
  count(n)

panel <- panel %>% mutate(total_pv_size = pv_count * avg_size)

panel1 <- panel %>%
  arrange(GEOID, year) %>%
  group_by(GEOID) %>%
  mutate(
    cum_pv_size = cumsum(replace_na(total_pv_size, 0))
  ) %>%
  ungroup() %>%
  filter(year >= 2010, year <= 2025)


acs_1014 <- read_csv(
  "/Users/XXXXXX/ACS_CA_2010-2014.csv",
  col_types = cols(GEOID = col_character())
)

acs_1519 <- read_csv(
  "/Users/XXXXXX/ACS_CA_2015-2019.csv",
  col_types = cols(GEOID = col_character())
)

acs_2024 <- read_csv(
  "/Users/XXXXXX/ACS_CA_2020-2024.csv",
  col_types = cols(GEOID = col_character())
)


expand_acs_years <- function(data, years) {
  
  data %>%
    slice(rep(seq_len(n()), each = length(years))) %>%
    mutate(
      year = rep(years, times = nrow(data))
    )
}


# 2010-2014 ACS -> 2010, 2011, ..., 2014
acs_1014_panel <- expand_acs_years(
  acs_1014,
  2010:2014
)

# 2015-2019 ACS -> 2015, ..., 2019
acs_1519_panel <- expand_acs_years(
  acs_1519,
  2015:2019
)

# 2020-2024 ACS -> 2020, ..., 2025
acs_2024_panel <- expand_acs_years(
  acs_2024,
  2020:2025
)


acs_panel <- bind_rows(
  acs_1014_panel,
  acs_1519_panel,
  acs_2024_panel
)
acs_panel <- acs_panel %>% arrange(GEOID, year)

panel1 <- panel1 %>%
  mutate(
    GEOID = as.character(GEOID),
    year = as.integer(year)
  )

panel_census <- panel1 %>%
  left_join(
    acs_panel,
    by = c("GEOID", "year")
  )


panel_census %>%
  filter(is.na(Total_pop)) %>%
  distinct(GEOID) %>%
  arrange(GEOID)


panel_census$white_rate <- panel_census$White/panel_census$Total_pop
panel_census$black_rate <- panel_census$Black/panel_census$Total_pop
panel_census$asian_rate <- panel_census$Asian/panel_census$Total_pop
panel_census <- panel_census %>% mutate(other_race = (Total_pop-White-Black-Asian)/Total_pop)
panel_census$hispanic_rate <- panel_census$Hispanic/panel_census$Total_pop
panel_census <- panel_census %>% mutate(senior = Age_65over/Total_pop)
panel_census <- panel_census %>% mutate(bachelor_rate = Bachelor/Pop_25over)
panel_census <- panel_census %>% mutate(unemployed_rate = Unemployed/Pop_16over)
panel_census <- panel_census %>% mutate(mhi_million = MHI/1000000)
panel_census <- panel_census %>%
  filter(suit_area != 0)
panel_census <- panel_census %>% mutate(PV_Installation_Index = cum_pv_size*6/suit_area)
panel_census <- panel_census %>% mutate(PV_area = cum_pv_size*6)
panel_census <- panel_census %>% mutate(PV_area_million = PV_area/1000000)

pv1 <- feols(PV_Installation_Index ~ senior + black_rate + asian_rate + other_race + hispanic_rate + bachelor_rate + unemployed_rate + mhi_million
             |  GEOID + year, 
             data = panel_census, 
             vcov = "hetero")
summary(pv1)

pv2 <- feols(PV_area_million ~ senior + black_rate + asian_rate + other_race + hispanic_rate + bachelor_rate + unemployed_rate + mhi_million
             |  GEOID + year, 
             data = panel_census, 
             vcov = "hetero")
summary(pv2)

get_cons <- function(model, data, depvar) {
  
  data_used <- data[fixest::obs(model), ]
  
  vars <- c(
    "senior", "black_rate", "asian_rate",
    "other_race", "hispanic_rate", "bachelor_rate",
    "unemployed_rate", "mhi_million"
  )
  
  beta <- coef(model)
  beta <- beta[names(beta) %in% vars]
  
  X <- as.matrix(data_used[, names(beta), drop = FALSE])
  y <- data_used[[depvar]]
  N <- nrow(X)
  x_mean <- colMeans(X)
  
  cons <- mean(y) - sum(beta * x_mean)
  
  X_dm <- fixest::demean(
    X,
    f = list(data_used$GEOID, data_used$year),
    tol = 1e-10
  )
  
  e <- residuals(model)
  df_r <- fixest::degrees_freedom(model, type = "resid",
                                  vcov = "hetero")
  
  h <- as.numeric(
    1 / N - X_dm %*% solve(crossprod(X_dm), x_mean)
  )
  
  se_cons <- sqrt(N / df_r * sum((h * e)^2))
  
  t_cons <- cons / se_cons
  p_cons <- 2 * pt(-abs(t_cons), df = df_r)
  
  data.frame(
    Estimate = cons,
    Std.Error = se_cons,
    t.value = t_cons,
    p.value = p_cons,
    row.names = "Constant"
  )
}

# model1
get_cons(pv1, panel_census, "PV_Installation_Index")

# model2
get_cons(pv2, panel_census, "PV_area_million")
