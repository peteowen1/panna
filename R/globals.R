# Global variable declarations to avoid R CMD check NOTEs
# These are column names used in NSE (non-standard evaluation) operations

#' @importFrom stats setNames na.pass
NULL

# Suppress R CMD check notes for data.frame column names used in data.table NSE
# Add column names as they are used in package functions

utils::globalVariables(c(
  "epv_aerial_att",
  # All column names are snake_case

  # Match data columns
  "match_id",
  "match_url",
  "season",
  "season_end_year",
  "league",
  "date",
  "match_date",
  "home_team",
  "away_team",
  "home_goals",
  "away_goals",
  "home_xg",
  "away_xg",
  "home_team_id",
  "away_team_id",

  # Player data columns
  "player",
  "player_id",
  "player_name",
  "team",
  "home_away",
  "is_home",
  "pos",
  "position",
  "nation",
  "age",
  "min",
  "minutes",
  "is_starter",

  # Splint columns
  "splint_id",
  "splint_num",
  "start_minute",
  "end_minute",
  "duration",
  "npxgd",
  "npxgd_per_90",
  "npxg_home",
  "npxg_away",

  # Event columns
  "event_type",
  "minute",
  "is_goal",
  "is_sub",
  "is_penalty",
  "is_own_goal",

  # Statistics columns (snake_case versions)
  "gls",
  "ast",
  "sh",
  "so_t",
  "xg",
  "npxg",
  "crd_r",
  "touches",
  "tkl",
  "int",
  "blocks",

  # Rate stat columns
  "team_sequences",
  "estimated_sequences",

  # RAPM/SPM/Panna columns
  "rapm",
  "o_rapm",
  "d_rapm",
  "spm",
  "o_spm",
  "d_spm",
  "panna",
  "o_panna",
  "d_panna",
  "deviation",
  "coefficient",

  # Helper columns
  "n",
  "n_games",
  "total_minutes",
  "value",
  "name",
  "label",
  ".",

  # Player timing columns
  "on_minute",
  "off_minute",

  # Player stats function columns
  "kp",
  "clr",
  "err",
  "ga",
  "saves",
  "clean_sheet",

  # EPV model columns
  "chain_id",
  "chain_start_time",
  "chain_team_id",
  "chain_end_time",
  "chain_outcome",
  "chain_ends_in_goal",
  "chain_ends_in_shot",
  "chain_xg",
  "opponent_scores_next",
  "ends_in_goal",
  "next_opponent_chain_goal",
  "shots_in_chain",
  "action_in_chain",
  "action_type",
  "action_type_id",
  "action_id",
  "league_id",
  "result",
  "bodypart",
  "start_x",
  "start_y",
  "end_x",
  "end_y",
  "time_seconds",
  "period_id",
  "type_id",
  "outcome",
  "opta_type_id",
  "opta_type_name",
  "original_event_id",
  "attacks_right",
  "qualifier_json",
  "qualifiers_parsed",

  # EPV feature columns
  "distance_to_goal",
  "angle_to_goal",
  "zone_id",
  "in_penalty_area",
  "in_final_third",
  "pass_distance",
  "pass_angle",
  "is_forward",
  "is_progressive",
  "xpass",
  "epv",
  "passer_credit",
  "receiver_credit",
  "scores_this_possession",
  "concedes_next_possession",

  # Additional columns
  "completed",
  "second",
  "big_chance",
  "situation",
  "body_part",
  "x",
  "y",

  # Duel opponent columns (from merge_duel_rows)
  "opponent_player_id",
  "opponent_player_name",

  # merge_duel_rows helper columns
  "next_match_id",
  "next_period_id",
  "next_time",
  "next_action_type",
  "next_team_id_duel",
  "next_result",
  "next_player_id",
  "next_player_name",
  "is_duel_pair",
  "is_winner",
  "is_loser",

  # normalize_spadl_coordinates helper columns
  "mean_x",
  "i.attacks_right",

  # calculate_physical_discontinuity columns
  "phys_end_x",
  "phys_end_y",
  "phys_next_x",
  "phys_next_y",
  "phys_disc",
  "ref_team",
  "next_team",
  "next_start_x",
  "next_start_y",

  # convert_opta_to_spadl helper columns
  "end_x_new",
  "end_y_new",

  # EPV delta calculation columns (lead-based: next action values)
  "next_epv",
  "next_team_id",

  # Pass credit assignment temp columns
  "passer_share",
  "passer_blame",
  "position_scale",

  # data.table special symbols
  "..available_cols",
  "..feature_cols",
  "..outcome_cols",
  "..result_cols",

  # Duel merge helper columns
  "x_sum",
  "is_same_type_duel",
  "is_cross_type_duel",

  # EPV credit assignment helper columns
  "is_period_boundary",
  "next_epv_fixed",
  "next_team_fixed",
  "next_action",

  # Possession chain helper columns
  "prev_team_id",

  # Additional EPV/RAPM columns from R CMD check
  "abs_coef",
  "action_time",
  "action_type_num",
  "added_time",
  "chain_break",
  "chain_duration",
  "dist_after",
  "dist_before",
  "dx",
  "dy",
  "epv_as_actor",
  "epv_as_receiver",
  "epv_delta",
  "epv_duel_blame",
  "epv_model",
  "epv_total",
  "opponent_credit",
  "opponent_from_83",
  "event_id",
  "expected_xg",
  "feature",
  "has_shot",
  "has_goal",
  "is_headed_pass",
  "is_red_card",
  "last_action_result",
  "last_action_type",
  "mins_per_90",
  "minutes_played",
  "n_actions",
  "next_ends_in_goal",
  "next_goal_label",
  "next_shot_xg",
  "next_xg_label",
  "p_opponent_scores",
  "p_team_scores",
  "player_credit",
  "possession_change",
  "possession_velocity",
  "prev_action_type",
  "prev_period_id",
  "prev_result",
  "prev_time",
  "receiver_player_id",
  "receiver_player_name",
  "receiver_team_id",
  "result_success",
  "seconds_since_chain_start",
  "shot_xg",
  "team_id",
  "time_first",
  "time_last",
  "x_first",
  "x_last",
  "x_progression",

  # data.table join prefix columns (i. prefix)
  "i.action_id",
  "canon_name",
  "has_xm",
  "i.canon_name",
  "i.kp_is_goal",
  "i.kp_xa",
  "i.match_id",
  "i.splint_num",

  # data.table join prefix columns (x. prefix)
  "x.is_home",
  "x.player_id",
  "x.player_name",
  "x.team",

  # xmetrics (derive_xa / aggregate_player_xmetrics) columns
  "xa",
  "goals",
  "is_key_pass",
  "is_assist",
  "prev_action_id",
  "prev_player_id",
  "prev_player_name",
  "shots_on_target",
  "penalty_goals",
  "npgoals",
  "goals_minus_xg",
  "xg_per90",
  "xa_per90",
  "xpass_overperformance",
  "xpass_overperformance_per90",
  "xpass_avg",
  "sum_xpass",
  "passes_attempted",
  "passes_completed",

  # Opta pipeline columns (player-ratings-opta)
  "team_name",
  "team_position",
  "sub_on_minute",
  "sub_off_minute",
  "appearances",
  "npxg_per90",

  # Opta SPM expanded feature columns
  "flick_on_p90",
  "fwd_zone_pass_accuracy",
  "open_play_pass_accuracy",
  "crosses_open_play_accuracy",
  "bad_touch_rate",
  "errors_total_p90",
  "headed_goal_rate",
  "flick_on_accuracy",

  # data.table NSE columns from base R migration
  "mean_rapm",
  "total_shots",
  "total_goals",
  "total_xg",
  "finishing_modifier",
  "total_touches",
  "zero_xg_pct",
  "zero_xg_count",
  "n_splints",
  "is_bad",

  # Opta SPM Round 2 feature columns
  "back_zone_pass_accuracy",
  "chipped_pass_accuracy",
  "ibox_goal_rate",
  "obox_goal_rate",
  "penalty_conversion",
  "long_pass_own_to_opp_accuracy",
  "fifty_fifty_success",
  "poss_lost_ctrl_per_touch",

  # Match prediction pipeline columns
  "points",
  "offense",
  "defense",
  "home_sum_panna",
  "away_sum_panna",
  "home_sum_offense",
  "away_sum_offense",
  "home_sum_defense",
  "away_sum_defense",
  "home_sum_spm",
  "away_sum_spm",
  "match_status",
  "clean_name",
  "pos_group",
  "pos_grp",
  "panna_gk_scaled",
  ".is_gk_full",
  ".pos_grp_full",
  "modal_pos",
  "goals_scored",
  "goals_conceded",
  "xg_for",
  "xg_against",
  "win",
  "rest_diff",
  "elo_diff",
  "home_elo",
  "away_elo",
  "panna_diff",
  "offense_diff",
  "defense_diff",
  "spm_diff",
  "pred_home_goals",
  "pred_away_goals",
  "pred_goal_diff",
  "pred_total_goals",
  "prob_H",
  "prob_D",
  "prob_A",
  "pred_mean",
  "actual_mean",
  "bin",
  "prob",
  "actual",
  "attempts",

  # data.table NSE from match_prediction.R
  "..keep_cols",
  "days_since_last",
  "home_days_since_last",
  "away_days_since_last",

  # Estimated skills columns
  "days_since",
  "weighted_90s",
  "primary_position",
  "opponent_team",
  "i.team_name",
  "season_minutes",
  "n_matches",
  "minsPlayed",
  "is_gk",
  "is_df",
  "is_mf",
  "is_fw",

  # Context adjustment columns
  "opp_elo",
  "opp_factor",
  "competition",

  # Team skill feature columns
  "sk_att_composite",
  "sk_def_composite",
  "home_sk_att_composite",
  "away_sk_att_composite",
  "home_sk_def_composite",
  "away_sk_def_composite",
  "sk_att_diff",
  "sk_def_diff",

  # Player skill profile columns
  "confidence",

  # Estimated skills NSE columns (from R CMD check)
  ".mins_90",
  ".w_rate",
  ".wnum",
  ".wden",
  ".w",
  ".vals",
  ".denom",
  "mu0",
  "w_num",
  "w_den",
  "alpha0",
  "i.weighted_90s",
  "i.modal_pos",
  "i.pos_group",
  "i.player_name",
  "stat",
  "predicted",
  "avg_predicted",
  "last_predicted",
  "pct_vs_avg",
  "raw_rate",
  "raw_attempts",
  "raw_successes",
  "raw_p90",
  "total_90s",
  "raw_total",
  "prior_center",
  "skill",
  "w_successes",
  "w_attempts",
  "w_events",
  "w_exposure",
  "lambda",
  "half_life_days",
  "category",
  "pos_pct",
  "raw_avg",
  "league_avg",
  "pos_avg",
  "prior_strength",
  "decay_successes",
  "decay_attempts",
  "decay_events",
  "decay_exposure",
  "save_percentage",

  # Chain aggregation columns (aggregate_player_xmetrics / player_opta_chains)
  "chains_involved",
  "chain_actions",
  "successful_chains",
  "chain_goals",
  "chain_starts",
  "chain_shot_pct",
  "chain_goal_pct",
  "avg_actions_per_chain",
  "chains_p90",
  "chain_starts_p90",
  "chain_key",
  "is_goal_chain",

  # Chain summary columns (summarize_match_chains / summarize_player_chains)
  "total_chains",
  "chains_with_shot",
  "chains_with_goal",
  "avg_chain_length",
  "avg_chain_duration",
  "territory_pct",
  "possession_pct",
  "match_total",
  "max_x",
  "is_first",
  "is_last",
  "in_successful_chain",
  "progressive_chains",
  "key_chain_actions",

  # compare_players columns
  "shots",
  "assists",
  "key_passes",

  # aggregate_player_data internal columns

  # EPV label creation (.find_next_event helpers)
  "event_time",
  "event_team",
  "next_event_team",
  "extra_value",
  "next_extra_value",

  # PSR columns
  "psr_raw",
  "psr",
  "osr", "psv_league_offset",
  "dsr",
  "n_players",
  "x.event_team",
  "x.extra_value",

  # PSV columns (per-game player stat value)
  "psv_raw",
  "psv",
  "osv",
  "dsv",

  # WPA columns (win probability added)
  "wp",
  "wp_next",
  "wp_label",
  "wpa",
  "wpa_home",
  "wpa_actor",
  "wpa_receiver",
  "wpa_as_actor",
  "wpa_as_receiver",
  "wpa_total",
  "wpa_total_p90",
  "wpa_as_actor_p90",
  "wpa_as_receiver_p90",
  "wpa_adj",
  "max_wpa",
  "n_wpa_actions",
  "has_recv",

  # WP model features
  "time_remaining",
  "time_elapsed_frac",
  "score_diff",
  "xg_diff",
  "red_card_diff",
  "is_second_half",
  "home_goal",
  "away_goal",
  "cum_home_goals",
  "cum_away_goals",
  "home_xg_action",
  "away_xg_action",
  "cum_home_xg",
  "cum_away_xg",
  "home_red",
  "away_red",
  "cum_home_reds",
  "cum_away_reds",
  "red_cards_home",
  "red_cards_away",
  "red_card_team_id",
  "red_card_player_id",
  "red_team_id",
  "red_player_id",
  "epr_league_offset",
  "league_offset",
  "n_eff",
  "raw_offset",
  "beta_skill",
  "beta_elo",
  "beta_home",
  "beta_starter",
  "beta_elo_x_skill",
  "own_elo",
  "opp_elo",
  "is_starter",
  "gameStarted",
  "primary_position",
  "pos_group",
  ".md",
  ".mins",
  ".elo_diff",
  ".elo_100",
  ".is_home",
  ".is_starter",
  ".comp",
  ".pos_group",
  ".pos_fill",
  ".sey",
  ".snap",
  ".w_epr",
  ".lg_raw",
  ".poff",
  ".pdef",
  ".rc_per",
  ".rc_pid",
  ".dt_per",
  ".dt_tsec",
  ".orig_row",
  ".row_idx",
  ".per",
  ".tsec",
  ".pen_def_foul",

  # EPR columns (decay-weighted EPV ratings)
  "epr",
  "epr_offensive",
  "epr_defensive",
  "wt_games",
  "mins_frac",
  "w_off",
  "w_def",
  "epv_off_p90",
  "epv_def_p90",
  "sum_off",
  "sum_def",
  "wt_off",
  "wt_def",

  # Per-game EPV aggregation columns
  "epv_offensive",
  "epv_defensive",
  "epv_adj",
  "epv_offensive_adj",
  "epv_defensive_adj",

  # Unified player game ratings
  "piero_value",
  "piero_value_p90",

  # stat_rating columns
  "ci_alpha",
  "ci_beta",
  "ci_shape",
  "ci_rate_param",
  "ci_lower",
  "ci_upper",

  # Splint value metric columns
  "match_duration",
  "prorate",
  "val_home",
  "val_away",
  "epv_home",
  "epv_away",
  "wpa_away",
  "credit",
  "action_minute",
  "wp_delta_home",
  "i.epv_home",
  "i.epv_away",
  "i.wpa_home",

  # Match prediction value metric columns
  "epr_diff",
  "epr_off_diff",
  "epr_def_diff",
  "wpa_diff",
  "psv_diff",
  "sum_epr",
  "sum_epr_off",
  "sum_epr_def",
  "sum_wpa",
  "sum_psv",
  "wpa_rating",
  "psv_rating",
  "has_epr",
  "has_wpa",
  "has_psv",
  "has_psr",
  "sum_psr",
  "sum_osr",
  "sum_dsr",
  "psr_diff",
  "osr_diff",
  "dsr_diff",
  "centrality",
  "has_centrality",
  "avg_centrality",
  "min_centrality",
  "centrality_diff",
  "home_avg_centrality",
  "away_avg_centrality",
  "home_sum_psr",
  "away_sum_psr",
  "home_sum_osr",
  "away_sum_osr",
  "home_sum_dsr",
  "away_sum_dsr",
  "home_sum_epr",
  "away_sum_epr",
  "home_sum_epr_off",
  "away_sum_epr_off",
  "home_sum_epr_def",
  "away_sum_epr_def",
  "home_sum_wpa",
  "away_sum_wpa",
  "home_sum_psv",
  "away_sum_psv",
  "..epv_cols",
  "..wpa_cols",
  "..psv_cols",
  "..feature_names",
  "i.home_team_id",
  "i.match_duration",
  "red_card",
  "rapm_orig",
  "ref_date",
  "epv_passing",
  "epv_shooting",
  "epv_dribbling",
  "epv_aerial",
  "epv_keeping",
  "epv_shot_stopping",
  "epv_defending",

  # Opponent adjustment columns (adjust_epv_for_opponents / adjust_stats_for_opponents)
  "N",
  "total",
  "residual",
  "team_avg",
  "team_credit",
  "team_total_mins",
  "opp_adjustment",
  "opp_profile",
  "opp_team_id",
  "player_opp_adj",
  "match_date_num",
  "match_end",
  "i.team_avg",

  # Splint overlap / timing columns
  "splint_start",
  "splint_end",
  "splint_duration",
  "i.splint_start",
  "i.splint_end",
  "x.on_minute",
  "x.off_minute",
  "on_event_time",
  "off_event_time",
  "overlap_minutes",
  "eff_minute",
  "mins_share",
  "share",
  "end_time",

  # Red card / sub timing (create_splint_boundaries_fast)
  "card_time",
  "is_red",
  "red_time",
  "sub_time",
  "player_on",
  "player_off",

  # Physical discontinuity / motion features
  "prev_x",
  "prev_y",
  "prev_dx",
  "prev_dy",
  "prev_team",
  "same_team_prev",

  # Miscellaneous NSE columns
  "action_cat",
  "position_num",
  "second_num",
  "minute_num"
))

# xGOT / expected-minutes / EPR-career / shootout NSE columns (added 2026-06-16
# to clear R CMD check "undefined global functions or variables" warnings, which
# fail the build under error_on = "warning"). globalVariables accumulates across
# calls, so this is a separate block to keep the diff readable.
utils::globalVariables(c(
  "..rcols", ".def_adj", ".is_q", ".off_adj", "J", "a_mins", "a_n", "a_w",
  "anchor", "app_intl", "b_w", "base_def", "base_off", "beta_def", "beta_off",
  "bw", "canonical_id", "caps_decay", "career_intl_apps", "club_mins_30d",
  "club_mins_90d", "club_starts_90d", "coverage", "d_mins", "d_n", "date_int",
  "dates", "days_rest_team", "days_since_last_club", "days_since_last_intl",
  "decay", "em_raw", "epr_defensive_t1", "epr_defensive_t2", "epr_offensive_t1",
  "epr_offensive_t2", "epr_t1", "epr_t2", "expected_minutes",
  "expected_minutes_norm", "holdout_wmse", "i.away_goals", "i.home_goals",
  "i.match_date", "imputed_from_history", "intl_apps_180d", "intl_mins_180d",
  "intl_mins_30d", "intl_mins_540d", "intl_starts_180d", "is_best", "is_defb",
  "is_extra_time", "is_friendly", "is_fwdb", "is_gkb", "is_intl", "is_midb",
  "is_starter_pred", "is_tournament", "j_idx", "keeper_wpa", "key",
  "kicker_team", "kicks_scored", "kicks_taken", "last_intl_date", "last_played",
  "lineup_weight", "margin_poss", "match_reached_et", "match_seconds",
  "match_year", "mdate", "mean_y_def", "mean_y_off", "mean_y_tot", "method",
  "mins_clip", "mins_club", "mins_intl", "mins_prev_team_match", "mins_start_w",
  "mins_sub_w", "mins_when_start", "mins_when_sub", "modal_role", "mse_total",
  "n_appear", "n_apps", "n_caps_weighted", "n_games_tier_t1", "n_games_tier_t2",
  "n_obs", "n_start", "name_norm", "offset_def", "offset_off", "offset_tot",
  "p_def", "p_off", "p_start", "p_start_decay", "p_sub_given_bench",
  "pct_team_minutes", "placement_added", "played", "played_flag", "pos_team",
  "position_side", "prev_club_dateint", "prev_intl_dateint", "prev_match_id",
  "priority", "pt_j", "pt_key", "role", "rotation_idx", "season_weight",
  "shootout_wpa", "shootout_wpa_total", "shot_on_target", "shrink_w",
  "start_club", "start_intl", "started_prev_team_match", "starts_decay", "sw",
  "t1", "t2", "taker_wpa", "targeting", "team_id_next", "team_intl_count",
  "team_n_rated", "team_n_total", "teams", "tier", "tot_w", "total_mins",
  "tourn_mins_sofar", "tourn_starts_sofar", "tournament_match_num", "i.tournament_match_num", "w",
  "was_rated", "weight", "weight_bench", "weight_start", "weight_sub_on",
  "weight_total", "wp_first_kicker", "wt_games_tier_t1", "wt_games_tier_t2",
  "xgot", "xgot_placement", "xmargin", "y_def", "y_off", "y_tot", "years_gap",

  # SPM panel and spm_value NSE columns
  "target", "is_deviation", "row_role", "role_group", "mins", "window_minutes",
  "vintage_year", "pred_net", "pred_offense", "pred_defense", "off_glmnet",
  "off_xgb", "def_glmnet", "def_xgb"
))

# Shot context (R/shot_context.R) NSE columns
utils::globalVariables(c(
  "ev_ord", "idx", "t", "other", "j_idx", "a_idx", "a_t", "a_period", "a_x", "a_y", "a_len",
  "has_assist", "o_idx", "o_pos", "o_t", "o_period", "opp_idx", "opp_t", "opp_period",
  "poss_secs", "poss_passes", "p_idx", "r_idx", "r_t", "r_period", "rebound", "g_idx", "og",
  "scorer", "goals_for", "goals_against", "score_diff", "i.teams", "i.goals_for", "i.goals_against",
  "right", "r_prev", "n_prev", "match_date", "body_part", "is_own_goal"
))

# .ng_breakdown() / .ng_play_type() (R/ng_breakdown.R).
utils::globalVariables(c(
  "value_own", "play_type", "net_goals", "ng_recon", "pre", "owed", "got", "tot", "s", "games", "n", "bucket"
))

# .clean_goal_events() (R/utils.R).
utils::globalVariables(c(".og", ".row", ".new_team", ".k", ".d", "n_timed", "ev_minute", ".gs", "shot_team", "sh_minute", "og",
                         "home_team_id", "away_team_id"))

# .aggregate_opta_player_stats() / compare_players() (R/player_stats_opta.R, R/compare_players.R).
utils::globalVariables(c("pid", "minutes", "player_id"))

# .add_territory_features() (R/psr.R): temp columns renamed into place on the opponent-shots lookup.
utils::globalVariables(c(".o_team", ".opp_shots"))

# returner_status() (R/returner_adjust.R, panna#497).
utils::globalVariables(c("md", "mins", "nm", "cum", "x.cum", "prev_md", "prev_team", "gap", "cm", "ret_md",
                         "days_out", "last_md", "last_team", "out_days", "out_cm", "still_out", "back",
                         "returning", "minutes_since_return", "team_id", "minutes_played", "match_date",
                         "first_pt", "r_after", "jump", "episode", "ep_cm", "ep_days", "ep_mins", "cm_now",
                         "s_now", "rust", "club_matches_missed", "nb", "cb", "nb_now"))

# recompute_piero_percentile() (panna#507)
utils::globalVariables(c("piero", "piero_percentile", "total_piero", "pp", "i.pp"))

# M7b_BayesPrior_Age & concave longitudinal age curve (R/career_rapm.R, R/player_ratings_epv.R)
utils::globalVariables(c(
  ".y_val", ".m_wt", ".last_gl", ".w_to_last", "S_last", "W_last", "S_eff", "W_eff",
  "last_gl_date", "last_match_date", "lu_date", "i.lu_date", "days_inactive", ".dec_eff",
  "rating_m0", "rating_m1", "age_as_of", "age_delta", "rating", "piero_univ_p90",
  ".last_epv", ".last_true", ".pid_chr", ".lu_date", ".days_eff", ".last_match_date",
  "ospmr", "dspmr", "spmr"
))

# Red-card hygiene, joint team strength, EPV v2, and EPR man-adv exposure
utils::globalVariables(c(
  ".mid_tmp", ".rc_pid_tmp", ".in_lu_ok", ".sub_off", "i..sub_off",
  ".lu_on", ".lu_off", ".t1", ".t1_inc", ".t2_inc", ".t1_reds", ".t2_reds",
  "w_obs", ".on", ".off", ".dur", "mins_up", "mins_dn", "share_up", "share_dn",
  "man_adv_share", "rc_team", "rc_min"
))

# Strictly causal T-60m Confirmed-XI shock overlay (R/xi_shock_overlay.R)
utils::globalVariables(c(
  "tp", ".snap_cutoff", "snapshot_date", "gk_gsaa_eb", "gsaa", "xgot_faced",
  ".post_cum_gsaa", ".post_cum_n", "n_st", "xi_pids"
))

# Residual-variance lambda coupling GK identification & Finishing/GSAA layer (R/career_rapm.R)
utils::globalVariables(c(
  "gk_mins", "tot_mins",
  "panna_xg", "panna_xg_offense", "panna_xg_defense", "panna_finishing", "panna_gsaa",
  "i.panna_finishing", "i.panna_gsaa", "i.alpha",
  ".a_sh_t", ".a_gk_t", ".w_sk", ".w_rt", ".ok_sh",
  ".wg", ".wexg", ".wexg_r", ".wm_r", ".g_d", ".exg_d", ".exg_r", ".m90_r", ".skill_mult",
  ".wgc", ".wegc", ".gc_d", ".egc_d", ".conc_mult", ".lu_last", "i..lu_last", ".inact", "last_d"
))
