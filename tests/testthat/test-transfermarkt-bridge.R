test_that("summarise_transfermarkt_club_priors is strictly causal and computes net spend", {
  vals <- data.table::data.table(
    player_id = c("p1", "p2", "p3", "p1"),
    club_name = c("Arsenal", "Arsenal", "Burnley", "Arsenal"),
    date = as.Date(c("2025-07-01", "2025-07-01", "2025-07-01", "2026-06-01")),
    market_value_eur = c(80e6, 60e6, 20e6, 999e6) # future 2026-06-01 MUST NOT leak!
  )
  tr <- data.table::data.table(
    date = as.Date(c("2025-08-01", "2025-08-15", "2026-07-01")),
    from_club = c("Burnley", "Other", "Other"),
    to_club = c("Arsenal", "Burnley", "Arsenal"),
    fee_eur = c(30e6, 15e6, 500e6) # future transfer MUST NOT leak!
  )
  out <- summarise_transfermarkt_club_priors(vals, tr, asof_date = as.Date("2025-09-01"))
  ars <- out[club_name == "Arsenal"]
  bur <- out[club_name == "Burnley"]

  expect_equal(ars$squad_val_eur, 140e6)
  expect_equal(ars$net_spend_12m_eur, 30e6)
  expect_equal(bur$squad_val_eur, 20e6)
  expect_equal(bur$net_spend_12m_eur, -15e6)
})

test_that("compute_transfermarkt_injury_load computes active injured squad share causally", {
  vals <- data.table::data.table(
    player_id = c("p1", "p2", "p3"),
    club_name = c("Milan", "Milan", "Milan"),
    date = as.Date("2025-08-01"),
    market_value_eur = c(50e6, 30e6, 20e6)
  )
  inj <- data.table::data.table(
    player_id = c("p1", "p2", "p3"),
    club_name = c("Milan", "Milan", "Milan"),
    from_date = as.Date(c("2025-09-01", "2025-07-01", "2025-11-01")), # p1 active, p2 recovered, p3 future!
    end_date  = as.Date(c("2025-10-15", "2025-08-15", "2025-12-01"))
  )
  res <- compute_transfermarkt_injury_load(inj, vals, asof_date = as.Date("2025-09-20"))
  expect_equal(res$n_injured, 1L)
  expect_equal(res$injured_val_eur, 50e6)
  expect_equal(res$injured_val_share, 0.50, tolerance = 1e-12)
})

test_that("build_causal_transfermarkt_squads uses transfer_history causally without future club leakage", {
  tr <- data.table::data.table(
    player_id = c("p1", "p1", "p2", "p3"),
    transfer_date = as.Date(c("2023-07-01", "2025-07-01", "2024-08-01", "2024-07-01")),
    to_team_name = c("Brighton", "Chelsea", "Brighton", "Retired")
  )
  vals <- data.table::data.table(
    player_id = c("p1", "p1", "p2", "p3"),
    date_unix = as.Date(c("2024-06-01", "2025-08-01", "2024-09-01", "2024-06-01")),
    value = c(40e6, 90e6, 25e6, 10e6)
  )
  # As of 2024-10-01: p1 is STILL at Brighton (40M), NOT Chelsea (future 2025 transfer!), p3 is Retired
  sq24 <- build_causal_transfermarkt_squads(tr, vals, asof_date = as.Date("2024-10-01"))
  expect_equal(nrow(sq24), 1L)
  expect_equal(sq24$club_name, "Brighton")
  expect_equal(sq24$squad_val_eur, 65e6)

  # As of 2025-09-01: p1 has moved to Chelsea (90M)
  sq25 <- build_causal_transfermarkt_squads(tr, vals, asof_date = as.Date("2025-09-01"))
  expect_equal(sq25[club_name == "Chelsea", squad_val_eur], 90e6)
  expect_equal(sq25[club_name == "Brighton", squad_val_eur], 25e6)
})

test_that("apply_transfermarkt_prior_to_probs preserves exact H<->A symmetry and simplex conservation", {
  p1 <- apply_transfermarkt_prior_to_probs(
    prob_H = c(0.45, 0.30), prob_D = c(0.25, 0.25), prob_A = c(0.30, 0.45),
    home_log_val = c(6.5, 4.0), away_log_val = c(4.0, 6.5), beta = 0.14
  )
  expect_equal(p1$prob_H + p1$prob_D + p1$prob_A, c(1.0, 1.0), tolerance = 1e-12)
  expect_equal(p1$prob_H[1], p1$prob_A[2], tolerance = 1e-12)
  expect_equal(p1$prob_D[1], p1$prob_D[2], tolerance = 1e-12)
  expect_true(p1$prob_H[1] > 0.45)

  # Missing valuation falls back neutrally to baseline
  p_na <- apply_transfermarkt_prior_to_probs(0.50, 0.25, 0.25, NA_real_, 5.0, beta = 0.14)
  expect_equal(c(p_na$prob_H, p_na$prob_D, p_na$prob_A), c(0.50, 0.25, 0.25), tolerance = 1e-12)
})
