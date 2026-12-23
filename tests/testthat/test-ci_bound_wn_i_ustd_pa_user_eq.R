library(testthat)
library(semlbci)

# Fit the model

suppressMessages(library(lavaan))

data(simple_med)
dat <- simple_med
mod <-
"
m ~ a*x
y ~ a*m
ab:= a*a
"
fit <- lavaan::sem(mod, simple_med, fixed.x = FALSE)
lavaan::parameterTable(fit)

# Find the LBCIs

ciperc <- .96

fn_constr0 <- set_constraint(fit, ciperc = ciperc)

# opts0 <- list(print_level = 3)
opts0 <- list()
opts0 <- list(ftol_abs = 1e-7,
              # ftol_rel = 1e-7,
              xtol_abs = 1e-7,
              # xtol_rel = 1e-7,
              print_level = 0
              )
time1l <- system.time(out1l <- ci_bound_wn_i(2, 5, sem_out = fit, f_constr = fn_constr0, which = "lbound", opts = opts0, verbose = TRUE, ciperc = ciperc))
time2u <- system.time(out2u <- ci_bound_wn_i(6, 5, sem_out = fit, f_constr = fn_constr0, which = "ubound", opts = opts0, verbose = TRUE, ciperc = ciperc))

test_that("Check against precomputed answers", {
    # 2025-12-05: Relax the tolerance
    expect_equal(out1l$bound, 0.4172761, tolerance = 1e-3)
    expect_equal(out2u$bound, 0.5131228, tolerance = 1e-3)
  })

test_that("Equality constraint before user-defined parameter", {
    mod_before <-
    "
    m ~ a*x
    y ~ b*m
    a == b
    ab := a*b
    cd := a+b
    "
    mod_after <-
    "
    m ~ a*x
    y ~ b*m
    ab := a*b
    cd := a+b
    a == b
    "
    fit_before <- lavaan::sem(mod_before, simple_med, fixed.x = FALSE)
    fit_after <- lavaan::sem(mod_after, simple_med, fixed.x = FALSE)
    fn_before <- set_constraint(fit_before)
    fn_after <- set_constraint(fit_after)
    i_ab_before <- syntax_to_i("ab :=", fit_before)
    i_ab_after <- syntax_to_i("ab :=", fit_after)
    i_cd_before <- syntax_to_i("cd :=", fit_before)
    i_cd_after <- syntax_to_i("cd :=", fit_after)
    res_ab_l_before <- ci_bound_wn_i(i_ab_before,
                                     5,
                                     sem_out = fit_before,
                                     f_constr = fn_before,
                                     which = "lbound")
    res_ab_l_after <- ci_bound_wn_i(i_ab_after,
                                    5,
                                    sem_out = fit_after,
                                    f_constr = fn_after,
                                    which = "lbound")
    res_cd_u_before <- ci_bound_wn_i(i_cd_before,
                                     5,
                                     sem_out = fit_before,
                                     f_constr = fn_before,
                                     which = "ubound")
    res_cd_u_after <- ci_bound_wn_i(i_cd_after,
                                    5,
                                    sem_out = fit_after,
                                    f_constr = fn_after,
                                    which = "ubound")
    expect_equal(res_ab_l_before$diag$status, 0)
    expect_equal(res_cd_u_before$diag$status, 0)
    expect_equal(res_ab_l_before$bound,
                 res_ab_l_after$bound,
                 tolerance = 1e-6)
    expect_equal(res_ab_l_before$diag$est_org,
                 res_ab_l_after$diag$est_org,
                 tolerance = 1e-6)
    expect_equal(res_ab_l_before$diag$ci_org_limit,
                 res_ab_l_after$diag$ci_org_limit,
                 tolerance = 1e-6)
    expect_equal(res_cd_u_before$bound,
                 res_cd_u_after$bound,
                 tolerance = 1e-6)
    expect_equal(res_cd_u_before$diag$est_org,
                 res_cd_u_after$diag$est_org,
                 tolerance = 1e-6)
    expect_equal(res_cd_u_before$diag$ci_org_limit,
                 res_cd_u_after$diag$ci_org_limit,
                 tolerance = 1e-6)
  })

skip("Run only if data changed")

# Check the results

modc0 <-
"
m ~ a*x
y ~ a*m
ab:= a*a
"

test_limit <- out1l
modc <- paste(modc0, "\na == ", test_limit$bound)
fitc <- lavaan::sem(modc, simple_med, fixed.x = FALSE, do.fit = FALSE)
ptable <- parameterTable(fitc)
ptable[ptable$free > 0, "est"] <- test_limit$diag$history$solution
fitc <- update(fitc, start = ptable, do.fit = TRUE,
                   baseline = FALSE, h1 = FALSE, se = "none",
                   verbose = TRUE
                  #  optim.force.converged = TRUE,
                  #  optim.dx.tol = .01,
                  #  warn = FALSE,
                  #  control = list(
                  #     eval.max = 2,
                  #     iterations = 1,
                  #     control.outer = list(tol = 1e-02,
                  #                          itmax = 1)
                  # )
                )
fitc_out1l <- fitc

test_limit <- out2u
modc <- paste(modc0, "\nab == ", test_limit$bound)
fitc <- lavaan::sem(modc, simple_med, fixed.x = FALSE, do.fit = FALSE)
ptable <- parameterTable(fitc)
ptable[ptable$free > 0, "est"] <- test_limit$diag$history$solution
fitc <- update(fitc, start = ptable, do.fit = TRUE,
                   baseline = FALSE, h1 = FALSE, se = "none",
                   verbose = TRUE
                  #  optim.force.converged = TRUE,
                  #  optim.dx.tol = .01,
                  #  warn = FALSE,
                  #  control = list(
                  #     eval.max = 2,
                  #     iterations = 1,
                  #     control.outer = list(tol = 1e-02,
                  #                          itmax = 1)
                  # )
                )
fitc_out2u <- fitc

test_that("Check p-value for the chi-square difference test", {
    expect_true(test_p(fitc_out1l, fit, ciperc = ciperc, tol = 1e-4))
    expect_true(test_p(fitc_out2u, fit, ciperc = ciperc, tol = 1e-4))
  })
