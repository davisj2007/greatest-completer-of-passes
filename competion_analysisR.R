
### Jake Davis Analytics
### "Greatest Completer of Passes NFL History"
### Using models to find insights
### Jake Davis
### 3/2/26

## load packages and set up environment ----------
{
  options(scipen = 999) # no scientific notation
  library(tidyverse) # tidy data science
  library(scales) # better scales for ggplots
  library(jsonlite) # read in json files
  library(tidyjson) # work with json more easily
  library(ebbr) # simple empirical bayes on beta-binomials
  library(stringdist) # string distance calcs
  library(tidymodels) # tidy machine learning
  library(multilevelmod) # ml extension for hierarchical models
  library(lme4) # linear mixed effects mods
  library(tsibble) # tidy time series dataframes
  library(feasts) # tidy time series model framework
  library(patchwork) # use math to combine plots
  
  #installed, but not loaded
  #library(geomtextpath) #label geom lines directly 
  #library(jsonlite) # load json files
  #library(tidyjson) # tidy json manipulation
  #library(nflreadr) # get nfl statistics from 1999 forward
  #library(here) # better project folder management
  #library(ggdist) # plot distributions
  #library(santoku) # tools for binning data
}

##> load my plotting package ------
source("~/Documents/R Projects/Jake Davis Analytics/jda_branding.R", echo = TRUE)

## set up fonts
setup_jda_fonts() 

### load data > -----------
# load historical data (pre 2018), downloaded from kaggle here -> https://www.kaggle.com/datasets/zynicide/nfl-football-player-stats
games_hist_raw <- jsonlite::fromJSON(here::here("data", "games_1512362753.8735218.json"), simplifyVector = FALSE)
profile_hist_raw  <- jsonlite::fromJSON(here::here("data", "profiles_1512362725.022629.json"), simplifyVector = FALSE,
                              flatten = T)

# flatten the json files
## player metadata
profile_hist <- tidyjson::spread_all(profile_hist_raw) %>% as_tibble()

## games history prior to 1999
games_hist <- tidyjson::spread_all(games_hist_raw) %>% 
  as_tibble() %>%
  # in the kaggle data, completions and attempts are reversed
  rename("passing_attempts" = passing_completions,
         "passing_completions" = passing_attempts,
         "season" = year) %>% 
  inner_join(profile_hist %>% 
               select(player_id, name, position, draft_year)
  ) %>%
  arrange(-passing_attempts) %>%
  mutate(player_display_name = str_trim(name),
         season = parse_number(season)) %>%
  filter(season < 1999, 
         passing_attempts > 0) %>%
  relocate(player_display_name, .before = everything())



# get by season passing summaries for data prior to 1999
## I am producing season summaries independently to ensure metadata normalization
passing_season_hist <- games_hist %>%
  mutate(passing_game = ifelse(passing_attempts > 0, 1, 0)) %>%
  group_by(player_display_name, player_id, name, position, season, team) %>%
  summarize(across(starts_with("passing"), sum),
            total_games = n(),
            total_games_pass = sum(passing_game),
            .groups = "drop") %>%
  arrange(-passing_attempts)


## load recent season data, 1999 and beyond
game_recent <- nflreadr::load_player_stats(seasons = TRUE) %>%
  select(player_id, player_name, player_display_name, position, season, 
         team, 
         "passing_completions" = completions, 
         "passing_attempts" = attempts, 
         passing_yards,
         "passing_touchdowns" = passing_tds,
         passing_interceptions
         )

## summarize to passing seasons
passing_season_recent <- game_recent %>%
  mutate(passing_game = ifelse(passing_attempts > 0, 1, 0)) %>%
  group_by(player_id, player_name, player_display_name, position, team, season) %>%
  summarise(across(where(is.numeric), sum),
            total_games = n(),
            total_games_pass = sum(passing_game),
            .groups = "drop") %>%
  filter(passing_attempts > 0) %>% 
  arrange(-passing_attempts) 

### bind data into single sources
## bind game data
passing_games_raw <- games_hist %>%
  select(-player_id) %>%
  bind_rows(game_recent %>%   
              select(-player_id))

## bind season data
passing_seasons_raw <- passing_season_hist %>%
  select(-player_id) %>%
  bind_rows(passing_season_recent %>%
              select(-player_id))

### clean data ----

### let's normalize positions first
# get all positions
positions_raw <- passing_seasons_raw %>%
  distinct(position)

## convert positions into modern standards
position_clean <- positions_raw %>%
  mutate(
    primary_position = str_extract(position, "^[^-]+"),
    played_multiple  = as.integer(str_detect(position, "-")),
    position_clean = case_when(
      primary_position %in% c("HB","TB","FB","RB","B","BB", "WB") ~ "RB",
      primary_position %in% c("FL","SE") ~ "WR",
      primary_position == "E"  ~ "TE",
      primary_position %in% c("G", "C", "T") ~ "OL",
      primary_position %in% c("DT","DE") ~ "DL",
      primary_position == "CB" ~ "DB",
      primary_position %in% c("FS","SAF") ~ "S",
      primary_position %in% c("ILB","MLB","OLB") ~ "LB",
      is.na(primary_position)  ~ "Unknown",
      .default =  primary_position
    )  
    ) 

### now let's work on players
### since we're combining datasets with no common ID, we should 
### ensure that all of our players are the same

### some helper functions for id resolution
{
  name_dist <- function(a, b) {
    d <- stringdist::stringdist(a, b, method = "lv")
    d / pmax(stringr::str_length(a), stringr::str_length(b))
  }
  
  year_dist <- function(y1, y2, window = 10) {
    pmin(abs(y1 - y2) / window, 1)
  }
  
  pos_dist <- function(p1, p2) {
    as.numeric(p1 != p2)
  }
  
  composite_dist <- function(d_name, d_year, d_pos,
                             w_name = 0.75, w_year = 0.20, w_pos = 0.05) {
    w_name*d_name + w_year*d_year + w_pos*d_pos
  }
  }

# get list of total players and some metadata
tot_players <- passing_seasons_raw %>%
  left_join(position_clean) %>%
  distinct(player_display_name, position_clean) %>%
  arrange(player_display_name) %>%
  mutate(player_id = row_number())
  

# get the metadata of last season by ID for comparisons
player_year_meta <- passing_seasons_raw %>%
  left_join(position_clean) %>%
  group_by(player_display_name, position_clean) %>%
  summarize(year = max(season),
            .groups = "drop")

# create pairs, run distance calcs
name_pairs <- tot_players %>%
  left_join(player_year_meta) %>%
  mutate(player_name = str_squish(str_to_lower(player_display_name)),
         position    = str_to_lower(position_clean)) %>%
  select(player_id, player_name, year, position) %>%
  crossing(rename_with(., ~ paste0(.x, "_2"))) %>%
  filter(player_id < player_id_2) %>%
  mutate(
    d_name = name_dist(player_name, player_name_2),
    d_year = year_dist(year, year_2, window = 8),
    d_pos  = pos_dist(position, position_2),
    d_all  = composite_dist(d_name, d_year, d_pos,
                            w_name = 0.80, w_year = 0.15, w_pos = 0.05),
    s_all  = 1 - d_all
  ) %>%
  arrange(d_all)

# lets take a look
name_pairs %>% 
  filter(d_name < .15) %>% View()

## looks like we just need to consider Tom Tupa a punter!

### > create final data assets --------

### merge data with positions and do some cleanup
passing_games <- passing_games_raw %>%
  filter(passing_attempts > 0) %>%
  left_join(position_clean) %>%
  mutate(primary_position = ifelse(player_display_name == "Tom Tupa", "P", primary_position),
         position_clean = ifelse(player_display_name == "Tom Tupa", "P", position_clean),
         ompletion_pct = passing_completions / passing_attempts) %>%
  arrange(-passing_attempts) 

  # do the same for seasons
passing_seasons <- passing_seasons_raw %>% 
  left_join(position_clean) %>%
  mutate(completion_pct = passing_completions / passing_attempts,
         touchdown_pct = passing_touchdowns / passing_attempts,
         interception_rate = passing_interceptions / passing_attempts,
         ypc = ifelse(passing_completions == 0, 0, passing_yards / passing_completions),
         primary_position = ifelse(player_display_name == "Tom Tupa", "P", primary_position),
         position_clean = ifelse(player_display_name == "Tom Tupa", "P", position_clean))

# let's create an aggregated career dataset
passing_career <- passing_seasons %>%
  group_by(player_display_name, position_clean) %>%
  summarise(median_season = median(season),
            across(starts_with("passing"), sum),
            total_games = sum(total_games),
            total_games_pass = sum(total_games_pass),
            tot_seasons = n(),
            .groups = "drop") %>%
  mutate(completion_pct = passing_completions / passing_attempts,
         touchdown_pct = passing_touchdowns / passing_attempts,
         interception_rate = passing_interceptions / passing_attempts,
         ypc = ifelse(passing_completions == 0, 0, passing_yards / passing_completions))



#### ANALYSIS --------------

###> basic eda - ----

## pull top completers, raw
passing_career %>%
  arrange(-completion_pct, -passing_attempts, player_display_name) %>%
  slice_head(n = 10) %>%
  select("Name" = player_display_name, "Position" = position_clean, 
         "Completion %" = completion_pct, 
         "Completions" = passing_completions,
         "Attempts" = passing_attempts) %>%
  gt() %>%
  tab_header(
    title = "THE GREATEST?",
      subtitle = "Top 10 career completion percentage, by career attempts"
  ) %>%
  cols_align(
    align = "center",
    columns = c("Position", "Completion %", "Completions",  "Attempts")
  ) %>%
  fmt_percent(columns = `Completion %`, decimals = 0) %>%
  gt_jda_source_note("Since 1950, all numbers include playoff attempts") %>%
  gt_theme_jda() %>%
  gt_jda_substack_ready() %>%
  save_jda_table_substack(here::here("plots", "top_10_rawcp.png"), size = "full")
  

# how many players have completed 100% of attempts
passing_career %>%
  filter(completion_pct == 1) %>%
  count(passing_attempts) %>%
  mutate(pct = n / sum(n))
  

## pull top completers, standard attempt filter
passing_career %>%
  filter(passing_attempts >= 1500) %>%
  arrange(-completion_pct, -passing_attempts, player_display_name) %>%
  slice_head(n = 10) %>%
  select("Name" = player_display_name, "Position" = position_clean, 
         "Completion %" = completion_pct, 
         "Completions" = passing_completions,
         "Attempts" = passing_attempts) %>%
  gt() %>%
  tab_header(
    title = "THE (MORE) GREATEST?",
    subtitle = "Top 10 career completion percentage, min. 1,500 attempts"
  ) %>%
  cols_align(
    align = "center",
    columns = c("Position", "Completion %", "Completions",  "Attempts")
  ) %>%
  fmt_percent(columns = `Completion %`, decimals = 1) %>%
  fmt_number(columns = c("Completions", "Attempts"), decimals = 0) %>%
  gt_jda_source_note("Since 1950, all numbers include playoff attempts") %>%
  gt_theme_jda() %>%
  gt_jda_substack_ready() %>%
  save_jda_table_substack(here::here("plots", "top_10_minattempt.png"), size = "full")


# let's plot the relationship between attempts and CP on log scale
cp_v_attempt_p <- passing_career %>%
  ggplot(aes(passing_attempts, completion_pct)) + 
  geom_point(alpha = .4, color = jda_pink) + 
  geom_smooth(color = jda_white, se = F, method = lm) + 
  scale_y_continuous(labels = label_percent(accuracy = 1)) +
  scale_x_log10(labels = label_comma()) + 
  labs(x = NULL,
       y = NULL,
       title = str_to_upper("Players that threw more tended to complete more often"),
       subtitle = "Completion Percentage vs Passing Attempts (Log-Scale)",
       caption = add_jda_caption("Total career attempts, all players with at least one attempt since 1950"))

cp_v_attempt_p %>%
  add_jda_watermark() 

save_jda_plot(here::here("plots", "cp_vs_attempts.png"))

## get statistical correlation
passing_career %>%
  select(passing_attempts, completion_pct) %>%
  correlation::correlation()

## get statistical correlation with attempts filter
passing_career %>%
  filter(passing_attempts >= 1500) %>%
  select(passing_attempts, completion_pct) %>%
  correlation::correlation()

###lets find best completion percentage at each attempt level
#get ever attempt between 1 and max
thresholds <- tibble(
  min_attempts = seq(1, max(passing_career$passing_attempts))

)

# get the top by threshold
top_by_threshold <- thresholds %>%
  crossing(passing_career) %>%              
  filter(passing_attempts >= min_attempts) %>%
  group_by(min_attempts) %>%
  slice_max(
    order_by = completion_pct,
    n = 1,
    with_ties = FALSE
  ) %>%
  ungroup()

# deduplicate and get the table
top_by_threshold %>%
  group_by(player_display_name, position_clean, completion_pct) %>%
  summarize(min_attempts = min(min_attempts),
            .groups = "drop") %>%
  arrange(min_attempts) %>%
  mutate(comp_bars = completion_pct) %>%
  select("Min Attempts" = min_attempts,
         "Player" = player_display_name,
         "Position" = position_clean,
         "Completion %" = completion_pct,
         #comp_bars
         ) %>%
  gt() %>%
  tab_header(
    title = "JAKE BROWNING HAS ENTERED THE CHAT ",
    subtitle = "Top completion percentage by minimum attempt threshold - player shown holds from minimum until next attempt threshold" 
  ) %>%
  cols_align(
    align = "center",
    columns = c("Position", "Completion %")
  ) %>%
  #gt_jda_color_scale("Completion %") %>%
 # cols_label(comp_bars = "") %>%
  #gt_jda_bars(comp_bars, max_width = 20) %>%
  fmt_percent(columns = `Completion %`, decimals = 1) %>%
  fmt_number(columns = "Min Attempts", decimals = 0) %>%
  gt_jda_source_note("Ties are broken alphabeticaly by first name | All numbers include playoff passes") %>%
  gt_jda_stripes() %>%
  gt_theme_jda() %>%
  gt_jda_substack_ready() %>%
  save_jda_table_substack(here::here("plots", "cp_by_threshold.png"), size = "full")


# get completion percentage by year
cp_overtime_p <- passing_seasons %>% 
  group_by(season) %>%
  summarise(across(c(passing_attempts, passing_completions), sum),
            .groups = "drop") %>%
  mutate(completion_pct = passing_completions/passing_attempts) %>%
  ggplot(aes(season, completion_pct)) + 
  geom_line(color = jda_pink, size = 1) + 
  scale_y_continuous(breaks = breaks_pretty(), labels = label_percent(),
                     expand = expansion(c(.25, NA))) + 
  scale_x_continuous(breaks = breaks_extended(8)) +
  labs(x = NULL,
       y = NULL,
       title = str_to_upper("Completion Percentage rises and rises"),
       subtitle = "League average completion percentage by season",
       caption = add_jda_caption("All passers included, all games including playoffs"))



cp_overtime_p %>%
  add_jda_watermark()

save_jda_plot(here::here("plots", "cp_overtime.png"))


# get slope cp over time
passing_seasons %>% 
  group_by(season) %>%
  summarise(across(c(passing_attempts, passing_completions), sum),
            .groups = "drop") %>%
  mutate(completion_pct = passing_completions/passing_attempts) %>%
  lm(completion_pct ~ season, data = .) %>%
  parameters::standardise_parameters()



# plot every single qb passing season attempts by decade
pa_season_p <- passing_seasons %>%
  filter(position_clean == "QB") %>%
  mutate(decade = floor(season %/% 10) * 10) %>%
  ggplot(aes(passing_attempts, as_factor(decade))) + 
  ggbeeswarm::geom_quasirandom(alpha = .4,
                               size = .4,
                               varwidth = T,
                               method = "tukeyDense",
                               color = jda_yellow) + 
  scale_x_continuous(breaks = breaks_pretty(10)) + 
 # ggdist::stat_interval(.width = c(.5, .8, .95, 1))  + 
  # scale_color_jda(name = NULL,
  #                 labels = c("50%", "80%", "95%", "Max"),
  #                 breaks = c(.5, .8, .95, 1)
  # ) + 
  labs(
    x = NULL,
    y = NULL,
    title = "<INSERT KYLO REN MEME>",
    subtitle = "Passing attempts per season per QB, by decade",
    caption = add_jda_caption("All QBs with at least one attempt")
  )


ypc_p <- passing_seasons %>%
  filter(position_clean == "QB") %>%
  group_by(season) %>%
  summarise(passing_attempts = sum(passing_attempts),
            passing_completions = sum(passing_completions),
            yards = sum(passing_yards),
            .groups = "drop") %>%
  mutate(ypc = yards / passing_completions) %>%
  ggplot(aes(season, ypc)) + 
  geom_line(color = jda_yellow) + 
  scale_y_continuous(breaks = breaks_extended(),
                     limits = c(10, 15)) + 
  scale_x_continuous(breaks = breaks_extended(8)) +
  labs(x = NULL,
       y = NULL,
       title = "<INSERT A MEME THAT SAYS LESS>",
       subtitle = "Yards per completion, by season",
       caption = add_jda_caption("All QBs with at least one attempt")
  ) 

add_jda_watermark(pa_season_p) + add_jda_watermark(ypc_p) 


save_jda_plot(here::here("plots", "meme_plots.png"), width = 13)


passing_seasons %>%
  filter(position_clean == "QB") %>%
  mutate(attempts_per = passing_attempts / passing_game) %>%
  group_by(season) %>%
  summarise(attempts_per = mean(attempts_per)) %>%
  filter(season == max(season) | season == min(season)) %>%
  mutate(lag = attempts_per / lag(attempts_per) - 1)


passing_seasons %>%
  filter(position_clean == "QB") %>%
  group_by(season) %>%
  summarise(passing_attempts = sum(passing_attempts),
            passing_completions = sum(passing_completions),
            yards = sum(passing_yards),
            .groups = "drop") %>%
  mutate(ypc = yards / passing_completions) %>%
  filter(season == max(season) | season == min(season)) %>%
  mutate(lag = ypc / lag(ypc) - 1)


dist_cp_p <- passing_seasons %>% 
  filter(position_clean == "QB", passing_attempts > 50) %>%
  ggplot(aes(season, completion_pct, group = as_factor(season))) +
  geom_boxplot(color = jda_pink) + 
  scale_y_continuous(breaks = breaks_pretty(), labels = label_percent(),
                     expand = expansion(c(.25, NA))) + 
  scale_x_continuous(breaks = breaks_extended(8)) + 
  labs(x = NULL,
       y = NULL,
       subtitle = "Distribution")


cv_cp_p <- passing_seasons %>%
  filter(position_clean == "QB", passing_attempts >= 150) %>%
  group_by(season) %>%
  summarize(completion_sd = sd(completion_pct),
            completion_pct = sum(passing_completions) / sum(passing_attempts)) %>%
  mutate(cp_coef_var = completion_sd / completion_pct) %>%
  ggplot(aes(season, cp_coef_var)) + 
  geom_line(color = jda_cyan) + 
  geom_smooth(color = jda_pink) + 
  scale_y_continuous(breaks = breaks_pretty(), labels = label_percent(),
                     expand = expansion(c(.25, NA))) + 
  scale_x_continuous(breaks = breaks_extended(8)) + 
  labs(x = NULL,
       y = NULL,
       subtitle = "Coefficent of Variation")

(dist_cp_p / cv_cp_p) + 
  plot_annotation(title ="QBS ARE GETTING MORE CONSISTENT",
                  subtitle = "Completion percentage, by season",
                  caption = add_jda_caption("QBs with greater than 50 attempts in season")) + 
  plot_layout(axes = "collect") 

save_jda_plot(here::here("plots", "cv_dist_cp.png"), height = 7)


###> model building time -------

### feature build, seasonal component
cp_decomp <- passing_seasons %>%
  group_by(season) %>%
  summarise(across(c(passing_attempts, passing_completions), sum),
            .groups = "drop") %>%
  mutate(completion_pct = passing_completions/passing_attempts) %>%
  as_tsibble(index = season) %>%
  model(
    STL(completion_pct, iterations = 50)
    ) %>%
  components()
        
cp_decomp %>% 
  autoplot(color = jda_pink)


cp_trend <- cp_decomp %>%
  select(season, trend, remainder) %>%
  as_tibble() %>%
  mutate(
    trend_logit = qlogis(trend),
    trend_logit_z = (trend_logit - mean(trend_logit)) / sd(trend_logit),
    # Remainder is on probability scale as a deviation, convert to logit-scale deviation
    remainder_logit_z = scale(remainder)[,1]
  )



passing_season_md <- passing_seasons %>%
  left_join(cp_trend) %>%
  mutate(total_games_z = as.numeric(scale(total_games)),
         total_games_pass_z = as.numeric(scale(total_games_pass)),
         ypc_z = as.numeric(scale(ypc)),
         ypc_c = ypc - median(ypc),
         log_attempts_c = log1p(passing_attempts) - median(log1p(passing_attempts)),
         position_clean = fct_relevel(position_clean, "QB")
  ) %>%
  ungroup() %>%
  filter(!is.na(player_display_name))


###>> Build the statistical model to estimate random effects ---------
### and get shrinkage for free

estimate_mod <- 
  glmer(
    # outcome = completion percentage
    cbind(passing_completions, passing_attempts - passing_completions) ~ 
     
      # fixed effects, logit scaled from STL and centered lg attempts
      trend_logit_z + 
      remainder_logit_z + 
      log_attempts_c + 
      
      # position as a factor variable
      position_clean + 
      
      # players as a random effect - estimate their impact with differing slopes
      (1 | player_display_name),
    data = passing_season_md,
    family = binomial, # count data = binomial
    
    # these controls will help convergence
    control = glmerControl(
      optimizer = "nlminbwrap",
      optCtrl = list(maxfun = 200000) 
    )
  )

# check model summary
summary(estimate_mod)

## how does the model fit?
passing_season_md %>%
  mutate(
    tibble(
      est = predict(estimate_mod, newdata = ,, type = "response")
    )
  ) %>%
  metrics(estimate = est, truth = completion_pct)

## how does the model fit, but by attempts
passing_season_md %>%
  mutate(
    tibble(
      est = predict(estimate_mod, newdata = ,, type = "response")
    )
  ) %>%
  mutate(attempt_bins = santoku::chop_width(passing_attempts,
                                            width = 50,
                                            start = 0)) %>%
  #group_by(attempt_bins) %>%
  filter(passing_attempts >= 100) %>%
  metrics(estimate = est, truth = completion_pct)
  filter(.metric == "rmse") %>%
  drop_na() %>%
  ggplot(aes(.estimate, fct_rev(attempt_bins))) + 
  geom_col()



# get passing career with shrunken estimates from the model
pc_shrunken <- passing_season_md %>%
  bind_cols(
    predict(estimate_mod, newdata = passing_season_md, se.fit = TRUE)
    ) %>%
  mutate(est = plogis(fit),
         low_est = plogis(fit - 1.96 * se.fit),
         up_est = plogis(fit + 1.96 * se.fit)) %>%
  mutate(implied_completions = est * passing_attempts,
         upper_completions = up_est * passing_attempts,
         lower_completions = low_est * passing_attempts) %>%
  group_by(player_display_name, position_clean) %>%
  summarize(across(c(passing_completions, passing_attempts, 
                     implied_completions, upper_completions, lower_completions), sum),
            .groups = "drop") %>%
  mutate(completion_pct = passing_completions/passing_attempts,
         shrunken = implied_completions / passing_attempts,
         shrunken_high = upper_completions / passing_attempts,
         shrunken_low = lower_completions / passing_attempts, 
         chg = completion_pct - shrunken) %>%
  arrange(-shrunken)


## develop the isolated completion effect and derivative metrics
# Extract components
fe <- fixef(estimate_mod)
re_player <- ranef(estimate_mod, condVar = TRUE)$player_display_name

# Player BLUPs and SEs
player_re <- tibble(
  player_display_name = rownames(re_player),
  u_hat = re_player[, "(Intercept)"],
  u_sd = sqrt(attr(re_player, "postVar")[1, 1, ])
)

# Define "neutral environment" explicitly
# Intercept + average era (0) + typical attempts (0, since centered) + reference position
neutral_eta <- fe[["(Intercept)"]]

# Compute isolated completion effects
isolated_completion_re <- player_re %>%
  mutate(
    # Player's log-odds in neutral environment
    eta_hat = neutral_eta + u_hat,
    
    # CIs on logit scale, then transform
    eta_lo = eta_hat - 1.96 * u_sd,
    eta_hi = eta_hat + 1.96 * u_sd,
    
    # Transform to probability
    iso_exp = plogis(eta_hat),
    iso_lo = plogis(eta_lo),
    iso_hi = plogis(eta_hi)
  )


# join the estimates to career dataset and calculate
# some derivatives
  isolated_completion_raw <- passing_career %>%
  left_join(isolated_completion_re %>%
              select(player_display_name,
                     iso_exp,
                     iso_lo,
                     iso_hi)
  ) %>%
  mutate(delta = iso_exp - completion_pct,
         iso_percentile = percent_rank(iso_exp),
         )


# get the rough iso impact for a "starter"
avg_starter_iso <- isolated_completion_raw %>%
  filter(passing_attempts >= 1500) %>%
  summarise(mean_iso = mean(iso_exp)) %>%
  pull(mean_iso)


# get final table
isolated_completion <- isolated_completion_raw %>%
  mutate(iso_vs_avg = iso_exp - avg_starter_iso) %>%
  select(player_display_name, 
         position_clean, 
         median_season,
         completion_pct,
         iso_exp:iso_vs_avg, 
         passing_completions, passing_attempts) %>%
  arrange(-iso_percentile) %>%
  mutate(rank = row_number()) %>%
  left_join(pc_shrunken %>% 
              select(player_display_name,
                     position_clean, shrunken,
                     shrunken_high, shrunken_low))


# top 10 table
isolated_completion %>%
  slice_head(n = 10) %>%
  select(
    "Rank" = rank,
    "Player" = player_display_name,
    "Position" = position_clean,
    "Isolated Completion Effect" = iso_exp,
    "Percentile" = iso_percentile,
    "+/- Average" = iso_vs_avg,
    "Completion %" = completion_pct
  ) %>%
  gt() %>%
  tab_header(
    title = "THE TRUE GREATEST",
    subtitle = "Top 10 passers by Isolated Completion Effect"
) %>%
  cols_align(
    align = "center",
    columns = c(everything())
    ) %>%
  fmt_percent(columns = c("Isolated Completion Effect",
                          "Completion %", 
                          "+/- Average",
                          "Percentile"),
              decimals = 1) %>%
  gt_jda_stripes() %>%
  gt_jda_source_note("Isolated Completion Effect is derived from a statistical model") %>%
  gt_theme_jda() %>%
  gt_jda_substack_ready() %>%
  save_jda_table_substack(here::here("plots", "ICP_top10.png"), size = "full")

# get the median effect by decade
median_decade <- isolated_completion %>%
  mutate(decade = median_season %/% 10 * 10) %>%
  group_by(player_display_name, decade) %>%
  summarize(across(c(passing_completions, passing_attempts), sum),
            .groups = "drop") %>%
  mutate(completion_pct = passing_completions / passing_attempts) %>%
  filter(passing_attempts >= 1500) %>%
  group_by(decade) %>%
  summarize(med_cp = 
              #median(completion_pct))
              quantile(completion_pct,
                              probs = 1/2))

# top passer relative to median
decade_rel_p <- isolated_completion %>%
  mutate(decade = median_season %/% 10 * 10) %>%
  group_by(player_display_name, decade) %>%
  summarize(across(c(passing_completions, passing_attempts), sum),
            .groups = "drop") %>%
  mutate(completion_pct = passing_completions / passing_attempts) %>%
  filter(passing_attempts >= 1500) %>%
  group_by(decade) %>%
  slice_max(order_by = completion_pct, n = 1) %>%
  select(player_display_name, decade, completion_pct) %>%
  left_join(median_decade) %>%
  mutate(dist = completion_pct / med_cp-1) %>% 
  ggplot(aes(dist, fct_reorder(player_display_name, dist))) + 
  geom_col(fill = jda_yellow) +
  scale_x_continuous(labels = label_percent(),
                     breaks = breaks_extended()) +
  labs(x = NULL,
       y = NULL,
       subtitle = "Top passer per decade relative to median passer,\nin percentage change",
       caption = add_jda_caption("Passers added to decade based on their median season, minimum 1500 attempts"))

add_jda_watermark(decade_rel_p)
save_jda_plot(here::here("plots", "passer_decade_relative.png"))



## explore shrinkage with thresholds from before
threshold_names <- top_by_threshold %>%
  group_by(player_display_name, position_clean, completion_pct) %>%
  summarize(min_attempts = min(min_attempts),
            .groups = "drop") %>%
  arrange(min_attempts) %>%
  mutate(order = as_factor(player_display_name)) %>%
  select(player_display_name, order)

# show shrinkage effects and intervals
theshold_shrink_p <- isolated_completion %>% 
  inner_join(threshold_names) %>% View()
  ggplot(aes(shrunken, fct_rev(order))) + 
  geom_pointrange(aes(xmin = shrunken_low, xmax = shrunken_high,
                  color = "Shrunken Estimate")) + 
  geom_point(aes(x = completion_pct, 
                 color = "Observed Completion %"),
             size = 3) + 
  scale_color_manual(
    values = c(
      "Shrunken Estimate" = jda_cyan,
      "Observed Completion %" = jda_pink
    ),
    name = NULL
  ) +
  scale_x_continuous(labels = label_percent()) + 
  labs(x = NULL,
       y = NULL,
       subtitle = "Completion % vs Model Shrunken Estimates, Top QBs by attempt threshold",
       title = "OBSERVED AND ESTIMATES CONVERGE AS ATTEMPTS INCREASE",
       caption = add_jda_caption("Shrunken estimates from model, 95% CI"))

add_jda_watermark(theshold_shrink_p)
save_jda_plot(here::here("plots", "theshold_shrinkage.png"),
              width = 12)


# create bart starr counterfactuals
bs_cf <- bind_rows(
  passing_season_md %>%
    filter(player_display_name == "Bart Starr") %>%
    mutate(season = season + 55,
           series = "2010s"),
  passing_season_md %>%
    filter(player_display_name == "Bart Starr") %>%
    mutate(season = season + 45,
           series = "2000s"),
  passing_season_md %>%
    filter(player_display_name == "Bart Starr") %>%
    mutate(season = season + 35,
           series = "1990s"),
  passing_season_md %>%
    filter(player_display_name == "Bart Starr") %>%
    mutate(season = season + 25,
           series = "1980s"),
  passing_season_md %>%
    filter(player_display_name == "Bart Starr") %>%
    mutate(season = season + 15,
           series = "1970s"),
passing_season_md %>%
  filter(player_display_name == "Bart Starr") %>%
  mutate(series = "Actual")
) %>%
  select(player_display_name, series, season, completion_pct, passing_attempts, log_attempts_c, position_clean) %>%
  left_join(cp_trend) %>%
  mutate(
    tibble(
      est = predict(estimate_mod, newdata = ., type = "response")
  )) %>%
  mutate(est = ifelse(series == "Actual", completion_pct, est)) %>%
  select(player_display_name, season, series, completion_pct, est, passing_attempts) %>%
  arrange(season) %>%
  mutate(series = as_factor(series)) %>%
  group_by(series) %>%
  mutate(season_num = row_number()) %>%
  ungroup() %>% 
  drop_na()

# plot them
bs_cf_p <- bs_cf %>%
  ggplot(aes(season_num, est, color = series)) +
  geomtextpath::geom_textline(linewidth = 1, 
                              aes(label = series),
                              hjust = 1,
                              show.legend = F) + 
  scale_color_jda() + 
  scale_y_continuous(labels = label_percent(),
                     breaks = breaks_pretty()) +
  scale_x_continuous(breaks = breaks_extended(10)) + 
  labs(x = "Season #",
       y = NULL,
       color = NULL,
       title = "BART STARR WOULD HAVE BEEN A MODERN DAY MONSTER",
       subtitle = "Model estimated completion % by season number",
       caption = add_jda_caption("Model inputs remain consistent save for era adjustments (+15, +25, +35, +45, +55 years to Starr's actual seasons")) 

add_jda_watermark(bs_cf_p)
save_jda_plot(here::here("plots", "bart_starr_cf.png"))


# get brees CP through first 16 years
passing_seasons %>%
  filter(player_display_name == "Drew Brees") %>%
  arrange(season) %>%
  select(season, completion_pct, passing_attempts, passing_completions) %>%
  filter(row_number() <= 16) %>%
  summarize(completion_pct = sum(passing_completions) / sum(passing_attempts))

# get the career summaries for starr counterfactuals
bs_cf %>%
  mutata(completions = passing_attempts * est) %>%
  groutp_by(series) %>%
  summarize(completion_pct = sum(completions) / sum(attempts))



### visuals of model 
## raw vs iso completion rank
rank_chg_p <- isolated_completion %>%
  filter(passing_attempts >= 1500) %>%
  mutate(
    raw_rank = rank(-completion_pct),
    iso_rank = rank(-iso_exp),
    txt_color = case_when(
      iso_rank <= 25 ~ jda_cyan,
      iso_rank >= 190 ~ jda_pink,
      .default = jda_yellow
    ), 
    rank_diff = iso_rank - raw_rank
  ) %>% View()
  ggplot(aes(x = raw_rank, y = iso_rank)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "gray50") +
  geom_point(alpha = 0.7, aes(color = txt_color),
             size = .2) +
  ggrepel::geom_text_repel(
   # data = . %>% filter(abs(raw_rank - iso_rank) > 15) %>%
  #    slice_max(abs(raw_rank - iso_rank), n = 30),
    aes(label = player_display_name, color = txt_color),
    size = 3, max.overlaps = 30,
    family = "Orbitron"
  ) +
  scale_color_identity() +
  scale_x_reverse() + 
  scale_y_reverse() + 
  labs(
    x = "Rank by Raw Completion %",
    y = "Rank by Isolated Completion Effect",
    title = str_to_upper("Model adjustment reshuffles historical rankings"),
    subtitle = "Career rank in completion percentage vs isolated completion effect\nBlue indicates top 25 in isolated completion effect, pink indicates bottom 25",
    caption = add_jda_caption("QBs with 1,500 or more career attempts")
  ) 

add_jda_watermark(rank_chg_p)
save_jda_plot(here::here("plots", "rank_chg.png"), width = 10 * 1.6, height = 6 * 1.6)


## uncertainty estimtes by attempts
isolated_completion %>%
  mutate(iso_width = iso_hi - iso_lo) %>%
  ggplot(aes(x = passing_attempts, y = iso_width)) +
  geom_point(alpha = 0.4) +
  geom_smooth(color = jda_cyan, se = F) +
  scale_x_log10(labels = label_comma()) +
  scale_y_continuous(labels = label_percent()) + 
  labs(
    x = "Career Passing Attempts (log scale)",
    y = "95% CI Width",
    title = "Uncertainty shrinks with sample size"
  )

# show top 10 uncertainty distributions
top_ten_uncertainty_p <- isolated_completion_re %>%
  slice_max(order_by = eta_hat, n = 10)  %>%
  rowwise() %>%
  reframe(
    player_display_name = player_display_name,
    iso_sim = plogis(rnorm(10000, eta_hat, u_sd))
  ) %>%
  ggplot(aes(iso_sim, fct_reorder(player_display_name, iso_sim))) + 
  ggdist::stat_dist_slab(show.legend = F,
                         color = jda_cyan,
                         fill = jda_cyan) +
  scale_x_continuous(labels = label_percent(),
                     limits = c(.5, .65)) + 
  labs(x = NULL,
       y = NULL,
       title = "BART STARR IS NOT UNDISPUTED",
       subtitle = "Distribution of likely Isolated Completion Effect from 10,000 samples",
       caption = add_jda_caption("Top 10 players by mean Isolated Completion Effect estimate")
  )


add_jda_watermark(top_ten_uncertainty_p)
save_jda_plot(here::here("plots", "top_ten_uncertainty.png"), width = 10.1)


# show distributions for top by position
postion_ice_p <- isolated_completion_re %>%
  left_join(passing_career) %>%
  group_by(position_clean) %>%
  slice_max(order_by = eta_hat, n = 1)  %>%
  rowwise() %>%
  reframe(
    player_display_name = str_c(player_display_name," - ", position_clean, " (", number(passing_attempts, big.mark = ","),")"),
    iso_sim = plogis(rnorm(10000, eta_hat, u_sd))
  ) %>%
  ggplot(aes(iso_sim, fct_reorder(player_display_name, iso_sim))) + 
  ggdist::stat_dist_gradientinterval(fill = jda_pink) + 
  scale_x_continuous(labels = label_percent()) +
  coord_cartesian(xlim = c(.4, .65)) + 
  labs(x = NULL,
       y = NULL,
       title = "FEWER PASSES?  MORE UNCERTAINTY",
       subtitle = "Uncertainty of Isolated Completion Effect with Credible Intervals\nfrom 10,000 samples",
       caption = add_jda_caption("Top Isolated Completion Effect by position, with career attempts in parenthesis") 
  )


add_jda_watermark(postion_ice_p)
save_jda_plot(here::here("plots", "postion_ice_p.png"), width = 11)




###>> player comparisons - stats test ---------
compare_players <- function(player1, player2, data = isolated_completion_re) {
  
  p1 <- data %>% filter(player_display_name == player1)
  p2 <- data %>% filter(player_display_name == player2)
  
  # Difference in isolated effects (on logit scale)
  diff_logit <- p1$eta_hat - p2$eta_hat
  
  # SE of difference (variances sum for independent estimates)
  se_diff <- sqrt(p1$u_sd^2 + p2$u_sd^2)
  
  # z-test
  z <- diff_logit / se_diff
  p_value <- 2 * pnorm(-abs(z))
  
  tibble(
    player1 = player1,
    player2 = player2,
    iso1 = p1$iso_exp,
    iso2 = p2$iso_exp,
    diff = p1$iso_exp - p2$iso_exp,
    z = z,
    p_value = p_value
  )
}

compare_players("Bart Starr", "Otto Graham")

simulate_comparison <- function(player1, player2, data = isolated_completion_re, n_sim = 100000) {
  
  p1 <- data %>% filter(player_display_name == .env$player1)
  p2 <- data %>% filter(player_display_name == .env$player2)
  
  eta1_sim <- rnorm(n_sim, mean = p1$eta_hat, sd = p1$u_sd)
  eta2_sim <- rnorm(n_sim, mean = p2$eta_hat, sd = p2$u_sd)
  
  prob_1_better <- mean(eta1_sim > eta2_sim)
  
  tibble(
    player1 = player1,
    player2 = player2,
    iso1 = plogis(p1$eta_hat),
    iso2 = plogis(p2$eta_hat),
    prob_1_better = prob_1_better,
    prob_2_better = 1 - prob_1_better
  )
}

simulate_comparison("Bart Starr", "Antwaan Randle El")
  
  
### decompose model at the player level
explain_player <- function(player_name, model = estimate_mod, data = passing_season_md) {
  
  fe <- fixef(model)
  
  re_df <- ranef(model)$player_display_name
  player_re <- re_df[player_name, "(Intercept)"]
  
  player_data <- data %>%
    filter(player_display_name == .env$player_name)
  
  player_data %>%
    mutate(
      # Raw observation
      raw_pct = passing_completions / passing_attempts,
      raw_logit = qlogis(raw_pct),
      
      # Fixed effects contributions
      intercept = fe[["(Intercept)"]],
      trend_effect = trend_logit_z * fe[["trend_logit_z"]],
      remainder_effect = remainder_logit_z * fe[["remainder_logit_z"]],
      attempts_effect = log_attempts_c * fe[["log_attempts_c"]],
      
      # Environment prediction (what we'd expect given era + volume)
      environment_logit = intercept + trend_effect + remainder_effect + attempts_effect,
      environment_pct = plogis(environment_logit),
      
      # Residual: what's left after accounting for environment
      residual_logit = raw_logit - environment_logit,
      
      # Player random effect (constant across seasons)
      player_effect = player_re
    ) %>%
    select(season, passing_attempts, raw_pct, environment_pct, 
           residual_logit, trend_effect, remainder_effect, player_effect)
}

career_attribution <- function(player_name, model = estimate_mod, data = passing_season_md) {
  
  seasons <- explain_player(player_name, model, data)
  fe <- fixef(model)
  baseline <- fe[["(Intercept)"]]
  
  seasons %>%
    summarise(
      n_seasons = n(),
      total_attempts = sum(passing_attempts),
      
      # Weighted averages
      raw_pct = weighted.mean(raw_pct, passing_attempts),
      avg_trend = weighted.mean(trend_effect, passing_attempts),
      avg_remainder = weighted.mean(remainder_effect, passing_attempts),
      player_effect = first(player_effect)
    ) %>%
    mutate(
      player = .env$player_name,
      
      # Counterfactual predictions (all on probability scale)
      baseline_pct = plogis(baseline),
      iso_exp = plogis(baseline + player_effect),
      with_era = plogis(baseline + player_effect + avg_trend + avg_remainder),
      
      # Additive decomposition (in percentage points)
      skill_contribution = iso_exp - baseline_pct,
      era_contribution = with_era - iso_exp,
      
      .before = 1
    ) %>%
    select(player, raw_pct, baseline_pct, iso_exp, with_era,
           skill_contribution, era_contribution)
}

compare_decomposition <- function(player1, player2, model = estimate_mod, data = passing_season_md) {
  
  bind_rows(
    career_attribution(player1, model, data),
    career_attribution(player2, model, data)
  ) %>%
    select(player, raw_pct, iso_exp, baseline_pct, skill_contribution,
           avg_trend_effect, avg_remainder_effect, player_effect)
}


explain_player("Drew Brees")

bind_rows(
  career_attribution("Bart Starr"),
  career_attribution("Drew Brees")
) %>% glimpse

compare_decomposition("Bart Starr", "Drew Brees")

## save datasets ------
write_csv(passing_seasons, here::here("data", "passing_seasons.csv"))
write_csv(passing_career, here::here("data", "passing_career.csv"))
write_csv(isolated_completion, here::here("data", "isolated_completion_effect.csv"))

