test_that("grouped tunnel time continues across grouped states", {
  strategy <- define_strategy(
    transition = define_transition(
      0, 1, 0,
      0, 1, 0,
      0, 0, 1,
      state_names = c("A", "B", "C")
    ),
    A = define_state(cost = tunnel_time, qalys = 0),
    B = define_state(cost = tunnel_time, qalys = 0),
    C = define_state(cost = 0, qalys = 0)
  )

  expect_message(
    res <- run_model(
      strat = strategy,
      cycles = 3,
      method = "beginning",
      cost = cost,
      effect = qalys,
      init = c(A = 1, B = 0, C = 0),
      tunnel_groups = define_tunnel_groups(progression = c("A", "B"))
    ),
    "detected use of 'tunnel_time'"
  )

  expect_equal(res$run_model$.cost[[1]], 6)
  expect_setequal(names(res$eval_strategy_list[[1]]$counts), c("A", "B", "C"))
  expect_false(any(grepl("^\\.", names(res$eval_strategy_list[[1]]$counts))))
})

test_that("state_time_limit is rewritten for grouped states", {
  strategy <- define_strategy(
    transition = define_transition(
      1, 0,
      0, 1,
      state_names = c("A", "B")
    ),
    A = define_state(cost = state_time, qalys = 0),
    B = define_state(cost = 0, qalys = 0)
  )

  expect_no_error(
    run_model(
      strat = strategy,
      cycles = 2,
      method = "beginning",
      cost = cost,
      effect = qalys,
      init = c(A = 1, B = 0),
      tunnel_groups = define_tunnel_groups(group_ab = c("A", "B")),
      state_time_limit = c(A = 1, B = 1)
    )
  )
})
