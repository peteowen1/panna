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
