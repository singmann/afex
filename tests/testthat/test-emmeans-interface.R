context("interplay with emmeans")

test_that("ANOVA functions work with emmeans, univariate & multivariate", {
  skip_if_not_installed("emmeans")
  data(sk2011.1)
  a1 <- aov_ez(
    "id",
    "response",
    sk2011.1,
    between = "instruction",
    within = c("inference", "plausibility"),
    fun_aggregate = mean,
    include_aov = TRUE
  )
  em1 <- emmeans::emmeans(a1, ~inference, model = "univariate")
  em2 <- emmeans::emmeans(a1, ~inference, model = "multivariate")
  expect_is(em1, "emmGrid")
  expect_is(em2, "emmGrid")
  expect_equal(
    as.data.frame(summary(em2))$emmean,
    as.data.frame(summary(em1))$emmean
  )
  expect_false(isTRUE(all.equal(
    as.data.frame(summary(em2))$SE,
    as.data.frame(summary(em1))$SE
  )))

  em1 <- emmeans::emmeans(a1, ~ inference * plausibility, model = "univariate")
  em2 <- emmeans::emmeans(
    a1,
    ~ inference * plausibility,
    model = "multivariate"
  )
  expect_is(em1, "emmGrid")
  expect_is(em2, "emmGrid")
  expect_equal(
    as.data.frame(summary(em2))$emmean,
    as.data.frame(summary(em1))$emmean
  )
  expect_false(isTRUE(all.equal(
    as.data.frame(summary(em2))$SE,
    as.data.frame(summary(em1))$SE
  )))

  a1b <- aov_ez(
    "id",
    "response",
    sk2011.1,
    between = "instruction",
    within = c("plausibility", "inference"),
    fun_aggregate = mean,
    include_aov = TRUE
  )
  em1 <- emmeans::emmeans(a1b, ~inference, model = "univariate")
  em2 <- emmeans::emmeans(a1b, ~inference, model = "multivariate")
  expect_is(em1, "emmGrid")
  expect_is(em2, "emmGrid")
  expect_equal(
    as.data.frame(summary(em2))$emmean,
    as.data.frame(summary(em1))$emmean
  )
  expect_false(isTRUE(all.equal(
    as.data.frame(summary(em2))$SE,
    as.data.frame(summary(em1))$SE
  )))

  a2 <- aov_ez(
    "id",
    "response",
    sk2011.1,
    between = "instruction",
    within = c("inference"),
    fun_aggregate = mean,
    include_aov = TRUE
  )
  em1 <- emmeans::emmeans(a2, ~inference, model = "univariate")
  em2 <- emmeans::emmeans(a2, ~inference, model = "multivariate")
  expect_is(em1, "emmGrid")
  expect_is(em2, "emmGrid")
  expect_equal(
    as.data.frame(summary(em2))$emmean,
    as.data.frame(summary(em1))$emmean
  )
  expect_false(isTRUE(all.equal(
    as.data.frame(summary(em2))$SE,
    as.data.frame(summary(em1))$SE
  )))

  a3 <- aov_ez(
    "id",
    "response",
    sk2011.1,
    within = c("inference"),
    fun_aggregate = mean,
    include_aov = TRUE
  )
  em1 <- emmeans::emmeans(a3, ~inference, model = "univariate")
  em2 <- emmeans::emmeans(a3, ~inference, model = "multivariate")
  expect_is(em1, "emmGrid")
  expect_is(em2, "emmGrid")
  expect_equal(
    as.data.frame(summary(em2))$emmean,
    as.data.frame(summary(em1))$emmean
  )
  expect_false(isTRUE(all.equal(
    as.data.frame(summary(em2))$SE,
    as.data.frame(summary(em1))$SE
  )))

  a4 <- aov_ez(
    "id",
    "response",
    sk2011.1,
    between = "instruction",
    fun_aggregate = mean,
    include_aov = TRUE
  )
  em1 <- emmeans::emmeans(a4, ~instruction, model = "univariate")
  em2 <- emmeans::emmeans(a4, ~instruction, model = "multivariate")
  expect_is(em1, "emmGrid")
  expect_is(em2, "emmGrid")
  expect_equal(
    as.data.frame(summary(em2))$emmean,
    as.data.frame(summary(em1))$emmean
  )
  expect_true(isTRUE(all.equal(
    as.data.frame(summary(em2))$SE,
    as.data.frame(summary(em1))$SE
  )))

  ####
  data("sk2011.2")
  ab1 <- aov_ez(
    "id",
    "response",
    sk2011.2,
    between = "instruction",
    within = c("what", "validity", "type"),
    fun_aggregate = mean,
    include_aov = TRUE
  )
  em1 <- emmeans::emmeans(ab1, ~ what * validity * type, model = "univariate")
  em2 <- emmeans::emmeans(ab1, ~ what * validity * type, model = "multivariate")
  expect_is(em1, "emmGrid")
  expect_is(em2, "emmGrid")
  expect_equal(
    as.data.frame(summary(em2))$emmean,
    as.data.frame(summary(em1))$emmean,
    tolerance = 0.1
  )
  expect_false(isTRUE(all.equal(
    as.data.frame(summary(em2))$SE,
    as.data.frame(summary(em1))$SE
  )))

  em1 <- emmeans::emmeans(ab1, ~ validity * what * type, model = "univariate")
  em2 <- emmeans::emmeans(ab1, ~ validity * what * type, model = "multivariate")
  expect_is(em1, "emmGrid")
  expect_is(em2, "emmGrid")
  expect_equal(
    as.data.frame(summary(em2))$emmean,
    as.data.frame(summary(em1))$emmean,
    tolerance = 0.1
  )
  expect_false(isTRUE(all.equal(
    as.data.frame(summary(em2))$SE,
    as.data.frame(summary(em1))$SE
  )))

  em1 <- emmeans::emmeans(ab1, ~type, model = "univariate")
  em2 <- emmeans::emmeans(ab1, ~type, model = "multivariate")
  expect_is(em1, "emmGrid")
  expect_is(em2, "emmGrid")
  expect_equal(
    as.data.frame(summary(em2))$emmean,
    as.data.frame(summary(em1))$emmean,
    tolerance = 0.1
  )
  expect_false(isTRUE(all.equal(
    as.data.frame(summary(em2))$SE,
    as.data.frame(summary(em1))$SE
  )))
})

test_that("ANCOVA with emmeans is correct for univariate & multivariate", {
  skip_if_not_installed("emmeans")
  data(sk2011.1)
  # a1 <- aov_ez("id", "value", obk.long, between = c("treatment", "gender"),
  #              within = c("phase", "hour"), covariate = "age",
  #              observed = c("gender", "age"), factorize = FALSE)
  # emmeans(a1, ~ phase, model = "multivariate")
  # emmeans(a1, ~ phase, model = "univariate")
  #
  # emmeans(a1, ~ treatment, model = "multivariate")
  # emmeans(a1, ~ treatment, model = "univariate")
  # deactivated, see: https://github.com/rvlenth/emmeans/issues/32

  a2 <- aov_ez(
    "id",
    "value",
    obk.long,
    between = c("treatment", "gender"),
    covariate = "age",
    fun_aggregate = mean,
    observed = c("gender", "age"),
    factorize = FALSE,
    include_aov = TRUE
  )

  em1 <- emmeans::emmeans(a2, ~treatment, model = "univariate")
  em2 <- emmeans::emmeans(a2, ~treatment, model = "multivariate")
  expect_equal(summary(em1)$emmean, summary(em2)$emmean)
})

test_that("mixed works with emmeans", {
  skip_if_not_installed("emmeans")
  skip_on_cran()
  data(sk2011.1)
  emmeans::emm_options(lmer.df = "asymptotic")
  m1 <- mixed(
    response ~ instruction * inference * plausibility + (1 | id),
    sk2011.1,
    progress = FALSE
  )
  expect_is(emmeans::emmeans(m1, ~inference), "emmGrid")
  m2 <- mixed(
    response ~ inference + (inference | id),
    sk2011.1,
    progress = FALSE
  )
  expect_is(emmeans::emmeans(m2, ~inference), "emmGrid")
  m3 <- mixed(
    response ~ instruction + (inference | id),
    sk2011.1,
    progress = FALSE
  )
  expect_is(emmeans::emmeans(m3, ~instruction), "emmGrid")
})

test_that("mixed works with type=2 and all methods", {
  skip_if_not_installed("emmeans")
  emmeans::emm_options(lmer.df = "asymptotic")
  ## in all tests, data needs to be passed because of nested evaluation.

  data("sk2011.2")
  sk2_aff <- droplevels(sk2011.2[sk2011.2$what == "affirmation", ])

  mixed_kr <- mixed(
    response ~ inference * type + (1 | id),
    sk2_aff,
    type = 2,
    method = "KR",
    progress = FALSE
  )
  expect_is(emmeans::emmeans(mixed_kr, specs = c("type")), "emmGrid")

  mixed_s <- mixed(
    response ~ inference * type + (1 | id),
    sk2_aff,
    type = 2,
    method = "S",
    progress = FALSE
  )
  expect_is(emmeans::emmeans(mixed_s, specs = c("type")), "emmGrid")

  mixed_lrt <- mixed(
    response ~ type + (1 | id),
    sk2_aff,
    type = 2,
    method = "LRT",
    progress = FALSE
  )
  expect_is(emmeans::emmeans(mixed_lrt, specs = c("type")), "emmGrid")

  mixed_pb <- suppressWarnings(mixed(
    response ~ type + (1 | id),
    sk2_aff,
    type = 2,
    method = "PB",
    progress = FALSE,
    args_test = list(nsim = 10)
  ))
  expect_is(emmeans::emmeans(mixed_pb, specs = c("type")), "emmGrid")

  mixed_oldkr <- mixed(
    response ~ type + (1 | id),
    sk2_aff,
    type = 2,
    method = "nested-KR",
    progress = FALSE
  )
  expect_is(emmeans::emmeans(mixed_oldkr, specs = c("type")), "emmGrid")
})

test_that("emmeans works with mixed and expand_er = TRUE", {
  skip_if_not_installed("emmeans")
  skip_if_not_installed("MEMSS")
  data("Machines", package = "MEMSS")
  m2 <- mixed(
    score ~ Machine + (Machine || Worker),
    data = Machines,
    expand_re = TRUE,
    progress = FALSE
  )
  t1 <- emmeans::emmeans(m2, "Machine", lmer.df = "asymptotic")
  t2 <- emmeans::emmeans(m2, "Machine", lmer.df = "Satterthwaite")
  t3 <- emmeans::emmeans(m2, "Machine", lmer.df = "kenward-roger")

  expect_is(t1, "emmGrid")
  expect_is(t2, "emmGrid")
  expect_is(t3, "emmGrid")

  expect_is(summary(t1), "data.frame")
  expect_is(summary(t2), "data.frame")
  expect_is(summary(t3), "data.frame")
})


test_that("emmeans with mixed & expand_re = TRUE with pre 3.0 lmerTest objects", {
  skip_if_not_installed("emmeans")
  skip_on_cran()
  load("m_machines_lmerTest-pre3.0.rda")
  # load("tests/testthat/m_machines_lmerTest-pre3.0.rda")
  t1 <- emmeans::emmeans(m_machines, "Machine", lmer.df = "asymptotic")
  t2 <- emmeans::emmeans(m_machines, "Machine", lmer.df = "Satterthwaite")
  t3 <- emmeans::emmeans(m_machines, "Machine", lmer.df = "kenward-roger")

  expect_is(t1, "emmGrid")
  expect_is(t2, "emmGrid")
  expect_is(t3, "emmGrid")

  expect_is(summary(t1), "data.frame")
  expect_is(summary(t2), "data.frame")
  expect_is(summary(t3), "data.frame")
})

test_that("mixed works with scale() response and emmeans", {
  skip_if_not_installed("emmeans")
  data("sleepstudy", package = "lme4")
  m_raw <- mixed(
    Reaction ~ Days + (Days | Subject),
    data = sleepstudy,
    progress = FALSE
  )
  m_scaled <- mixed(
    scale(Reaction) ~ Days + (Days | Subject),
    data = sleepstudy,
    progress = FALSE
  )
  expect_s3_class(terms(m_scaled), "terms")
  expect_false(is.null(attr(terms(m_scaled), "predvars")))

  rg_scaled <- emmeans::ref_grid(m_scaled)
  expect_match(rg_scaled@misc$tran$name, "^scale\\(")

  em_raw <- summary(emmeans::emmeans(
    m_raw,
    ~Days,
    at = list(Days = c(0, 5))
  ))
  em_scaled <- summary(
    emmeans::emmeans(m_scaled, ~Days, at = list(Days = c(0, 5))),
    type = "response"
  )
  expect_equal(em_scaled$response, em_raw$emmean)
  expect_equal(em_scaled$SE, em_raw$SE)

  m_centered <- mixed(
    scale(Reaction, scale = FALSE) ~ Days + (Days | Subject),
    data = sleepstudy,
    progress = FALSE
  )
  em_centered <- summary(
    emmeans::emmeans(m_centered, ~Days, at = list(Days = c(0, 5))),
    type = "response"
  )
  expect_equal(em_centered$response, em_raw$emmean)
  expect_equal(em_centered$SE, em_raw$SE)

  data(sk2011.1)
  m_t2_raw <- mixed(
    response ~ instruction * inference + (1 | id),
    data = sk2011.1,
    type = 2,
    method = "LRT",
    progress = FALSE
  )
  m_t2_scaled <- mixed(
    scale(response, center = 50, scale = 10) ~
      instruction * inference + (1 | id),
    data = sk2011.1,
    type = 2,
    method = "LRT",
    progress = FALSE
  )
  expect_s3_class(terms(m_t2_scaled), "terms")
  em_t2_raw <- summary(emmeans::emmeans(m_t2_raw, ~instruction))
  em_t2_scaled <- summary(
    emmeans::emmeans(m_t2_scaled, ~instruction),
    type = "response"
  )
  expect_equal(em_t2_scaled$response, em_t2_raw$emmean)
  expect_equal(em_t2_scaled$SE, em_t2_raw$SE)
})

test_that("ANOVA functions work with scale() response and emmeans", {
  skip_if_not_installed("emmeans")
  data(obk.long)
  a_raw <- aov_ez(
    "id",
    "value",
    obk.long,
    between = "treatment",
    within = c("phase", "hour"),
    fun_aggregate = mean,
    include_aov = TRUE
  )
  a_ez_scaled <- aov_ez(
    "id",
    "value",
    obk.long,
    between = "treatment",
    within = c("phase", "hour"),
    transformation = "scale",
    fun_aggregate = mean,
    include_aov = TRUE
  )

  rg_ez <- emmeans::ref_grid(a_ez_scaled)
  expect_match(rg_ez@misc$tran$name, "^scale\\(")

  for (mod in c("multivariate", "univariate")) {
    em_raw <- summary(emmeans::emmeans(a_raw, ~treatment, model = mod))
    em_scaled <- summary(
      emmeans::emmeans(a_ez_scaled, ~treatment, model = mod),
      type = "response"
    )
    expect_equal(em_scaled$response, em_raw$emmean)
    expect_equal(em_scaled$SE, em_raw$SE)
  }

  a_car_custom <- aov_car(
    scale(value, center = 5, scale = 2) ~
      treatment + Error(id / (phase * hour)),
    data = obk.long,
    fun_aggregate = mean
  )
  em_raw_mult <- summary(emmeans::emmeans(a_raw, ~treatment))
  em_car_custom <- summary(
    emmeans::emmeans(a_car_custom, ~treatment),
    type = "response"
  )
  expect_equal(em_car_custom$response, em_raw_mult$emmean)
  expect_equal(em_car_custom$SE, em_raw_mult$SE)

  a_4_scaled <- aov_4(
    scale(value) ~ treatment + (phase * hour | id),
    data = obk.long,
    fun_aggregate = mean
  )
  em_4_scaled <- summary(
    emmeans::emmeans(a_4_scaled, ~treatment),
    type = "response"
  )
  expect_equal(em_4_scaled$response, em_raw_mult$emmean)
  expect_equal(em_4_scaled$SE, em_raw_mult$SE)

  a_bet_raw <- aov_car(
    value ~ treatment + Error(id),
    data = obk.long,
    fun_aggregate = mean
  )
  a_bet_centered <- aov_car(
    scale(value, scale = FALSE) ~ treatment + Error(id),
    data = obk.long,
    fun_aggregate = mean
  )
  em_bet_raw <- summary(emmeans::emmeans(a_bet_raw, ~treatment))
  em_bet_centered <- summary(
    emmeans::emmeans(a_bet_centered, ~treatment),
    type = "response"
  )
  expect_equal(em_bet_centered$response, em_bet_raw$emmean)
  expect_equal(em_bet_centered$SE, em_bet_raw$SE)
})

test_that("ANOVA functions preserve non-scale outer transformations with scaled attributes", {
  skip_if_not_installed("emmeans")
  data(obk.long)
  obk_prescaled <- obk.long
  obk_prescaled$z_pos <- scale(obk_prescaled$value) + 10
  obk_plain <- obk.long
  obk_plain$z_pos <- as.numeric(obk_prescaled$z_pos)

  for (tr in c("log", "sqrt")) {
    a_prescaled <- aov_ez(
      "id",
      "z_pos",
      obk_prescaled,
      between = "treatment",
      within = c("phase", "hour"),
      transformation = tr,
      fun_aggregate = mean
    )
    a_plain <- aov_ez(
      "id",
      "z_pos",
      obk_plain,
      between = "treatment",
      within = c("phase", "hour"),
      transformation = tr,
      fun_aggregate = mean
    )
    expect_null(attr(a_prescaled, "scale_params"))
    expect_identical(attr(a_prescaled, "transf"), tr)

    em_prescaled <- summary(
      emmeans::emmeans(a_prescaled, ~treatment),
      type = "response"
    )
    em_plain <- summary(
      emmeans::emmeans(a_plain, ~treatment),
      type = "response"
    )
    expect_equal(em_prescaled$response, em_plain$response)
    expect_equal(em_prescaled$SE, em_plain$SE)
  }

  a_shift <- aov_car(
    scale(value) + 1 ~ treatment + Error(id / (phase * hour)),
    data = obk.long,
    fun_aggregate = mean
  )
  a_mult <- aov_car(
    2 * scale(value) ~ treatment + Error(id / (phase * hour)),
    data = obk.long,
    fun_aggregate = mean
  )
  a_comp_log <- aov_car(
    log(scale(value) + 10) ~ treatment + Error(id / (phase * hour)),
    data = obk.long,
    fun_aggregate = mean
  )
  expect_null(attr(a_shift, "scale_params"))
  expect_null(attr(a_mult, "scale_params"))
  expect_null(attr(a_comp_log, "scale_params"))
})

test_that("afex_plot shows data and means on the same scale after scale()", {
  skip_if_not_installed("emmeans")
  skip_if_not_installed("ggplot2")
  data(obk.long)
  a_scaled <- aov_ez(
    "id",
    "value",
    obk.long,
    between = "treatment",
    within = c("phase", "hour"),
    transformation = "scale",
    fun_aggregate = mean
  )
  res <- afex_plot(a_scaled, "treatment", error = "mean", return = "data")
  raw_means <- tapply(res$data$y, res$data$treatment, mean)
  expect_equal(res$means$y, as.vector(raw_means[res$means$treatment]))
})
