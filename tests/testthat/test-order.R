test_that("weighted gains and losses agree with direct enumeration, including ties", {
  set.seed(17)
  for (i in 1:30) {
    s <- sample(-2:2, 39, TRUE)
    p <- sample(0:5, 39, TRUE) / 5
    y <- rep(c(TRUE, FALSE, FALSE), 13)
    w <- sample(0:10, 39, TRUE)
    mass <- outer(w[y], w[!y])
    credit <- function(x) (1 + sign(outer(x[y], x[!y], "-"))) / 2
    a <- credit(s)
    b <- credit(p)
    ans <- surv_order_pairs(s, p, y, w)
    expect_equal(ans$auc_score, weighted.mean(a, mass))
    expect_equal(ans$auc_probability, weighted.mean(b, mass))
    expect_equal(ans$gain, weighted.mean(pmax(b-a, 0), mass))
    expect_equal(ans$loss, weighted.mean(pmax(a-b, 0), mass))
    expect_equal(ans$difference, ans$gain - ans$loss)
  }
})

test_that("unknown outcomes, missing pairs and malformed inputs are distinguished", {
  d <- surv_order_pairs(c(1,1,0), c(.8,.1,.2), c(1,0,NA), c(1,2,0))
  expect_equal(d$gain, .5)
  expect_equal(d$loss, 0)
  expect_equal(d$controls, 1)
  expect_identical(surv_order_pairs(1,.5,1)$status, "no_pairs")
  expect_error(surv_order_pairs(1,.5,NA), "case")
  expect_error(surv_order_pairs(1,1.5,1), "probabilities")
  expect_error(surv_order_pairs(1,.5,1,-1), "weights")
  expect_error(surv_order_pairs(1,c(.1,.2),1:0), "aligned")
})

test_that("the fitted diagnostic shares evaluation horizons, references and conditional weights", {
  d <- survival::veteran
  f <- Surv(time, status) ~ age + karno
  m <- surv_fit(f, d, "cox")
  t <- c(90, 30)
  g <- surv_censor_fit(f, d, method = "cox")
  o <- surv_order(m, d, t, censoring_model = g)
  e <- surv_evaluate(m, d, "auc", times = t, censoring_model = g)
  expect_equal(o$auc_score, e$estimate)
  expect_equal(o$auc_probability, o$auc_score)
  expect_true(all(is.na(o$auc_restricted)))
  expect_equal(surv_order(m,d,t), surv_order(m,d,t,censoring_data=d))
  expect_error(surv_order(m,d,t,censoring_model=g,censoring_data=d), "not both")
  expect_error(surv_order(m,d,max(d$time)+1), "follow-up")
})

test_that("MTLR restricted area uses the integration grid up to the requested time", {
  d <- survival::veteran
  m <- surv_fit(Surv(time, status) ~ age + karno, d, "mtlr",
    params = list(intervals = 5L), seed = 42)
  o <- surv_order(m, d, c(30, 90))
  t <- c(m$risk_grid[m$risk_grid < 30], 30)
  S <- surv_predict(m, d, type = "survival", times = t)
  r <- -drop((S[,-1] + S[,-length(t)]) %*% diff(t))/2
  a <- survlearning:::.evaluation_setup(m, d, "auc", times = 30)
  case <- d$time <= 30 & d$status == 1
  w <- ifelse(case, 1/a$g_event, as.numeric(d$time > 30)/a$g_time)
  direct <- surv_order_pairs(r, 1-S[,length(t)], case, w)
  expect_equal(o$auc_restricted[1], direct$auc_score)
  expect_equal(o$auc_probability[1], direct$auc_probability)
})

test_that("equal AUCs can conceal reversals in both directions", {
  o <- surv_order_pairs(c(2,1,3), c(.5,.9,.1), c(1,0,0))
  expect_equal(o$difference, 0)
  expect_equal(o$gain, .5)
  expect_equal(o$loss, .5)
})

test_that("conditional weights, tied event and censoring times use identical pairs", {
  d <- data.frame(t = c(1,1,2,3,4,5,1,2,2,3,4,5),
    y = c(1,0,1,0,1,0,1,1,0,1,0,1), group = factor(rep(1:2, each=6)))
  f <- Surv(t,y) ~ group
  g <- surv_censor_fit(f,d,method="stratified")
  m <- surv_fit(f,d,"cox")
  s <- rep(c(0,1,2),4)
  p <- rep(c(.8,.8,.5,.2),3)
  local_mocked_bindings(surv_predict = function(object,newdata,type,times=NULL) {
    if (type == "risk") return(s)
    matrix(1-p,ncol=1)
  }, .package="survlearning")
  o <- surv_order(m,d,2,censoring_model=g)
  # Group 1 loses one of five after day-one events; group 2 loses one
  # of four after day-two events. Cases use the left limit.
  w <- c(1,0,5/4,5/4,5/4,5/4,1,1,0,4/3,4/3,4/3)
  a <- surv_order_pairs(s,p,d$t<=2 & d$y==1,w)
  expect_equal(o[names(a)],a)
})
