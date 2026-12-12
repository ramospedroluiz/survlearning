test_that("all copies of each bootstrap subject share a validation fold", {
  id <- c(3,3,3,1,2,2,4,6,6,7)
  z <- c(1,0,1,0,0,1,0)
  f <- .stability_folds(id, z, 3)
  expect_true(all(vapply(split(f,id), function(g) length(unique(g))==1, logical(1))))
  expect_setequal(unique(f), 1:3)
  expect_error(.stability_folds(rep(1,4), z, 2), "distinct")
})

test_that("finite draw variance partitions include singletons, ties and constants", {
  p <- rbind(c(.1,.3,.8),c(.5,.5,.5))
  v <- .stability_parts(p, c("A","A","B"))
  expect_equal(v$mean, c(.4,.5))
  expect_equal(v$within, c(.02/3,0))
  expect_equal(v$between, c(.08,0))
  expect_equal(v$sd^2, rowMeans((p-rowMeans(p))^2))
  expect_equal(.stability_parts(p,rep("A",3))$between,c(0,0))
  expect_equal(.stability_parts(p,letters[1:3])$within,c(0,0))
  expect_equal(mean(vapply(1:3,function(i) {
    .stability_parts(p,as.integer(1:3==i))$between[1]
  },numeric(1))), v$sd[1]^2/2)
})

test_that("selection is blind to external outcomes and squared errors reconcile", {
  d <- survival::veteran
  f <- Surv(time,status) ~ age + karno
  train <- d[1:100,]
  test <- d[101:137,]
  methods <- c(C="cox",W="aft",L="aft")
  params <- list(L=list(distribution="lognormal"))
  set.seed(123)
  before <- .Random.seed
  x <- surv_stability(f,train,test,methods,30,params=params,B=4,folds=3,seed=32,evaluate=TRUE)
  expect_identical(.Random.seed,before)
  y <- surv_stability(f,train,test[c("age","karno")],methods,30,params=params,B=4,folds=3,seed=32)
  expect_equal(x$choices,y$choices)
  expect_equal(x$risks,y$risks)
  expect_null(y$external)
  expect_equal(dim(x$cv),c(3L,4L,4L))
  expect_equal(unname(colSums(matrix(x$selection$frequency,3))),rep(1,4))
  expect_equal(x$external$mean_brier,with(x$external,brier_average_prediction+within+between))
  expect_equal(x$agreement$rms_difference^2,ifelse(x$agreement$disagreement==0,0,
    x$agreement$disagreement*x$agreement$rms_if_different^2))
  for(k in names(x$risks)) {
    a <- x$individual[x$individual$metric==k,]
    p <- x$risks[[k]]
    expect_equal(a$within+a$between,rowMeans((p-rowMeans(p))^2),ignore_attr=TRUE)
    for(b in 1:4) {
      v <- x$cv[,k,b]
      expect_equal(unname(x$choices[b,k]),names(v)[if(k=="brier") which.min(v) else which.max(v)])
    }
  }
  # Reproduce the first refit independently and use the ordinary package Brier score.
  set.seed(x$settings$seeds[1])
  draw <- sample.int(nrow(train),replace=TRUE)
  id <- x$choices[1,"brier"]
  pars <- if(id=="L") params$L else list()
  fit <- surv_fit(f,train[draw,],methods[[id]],params=pars)
  expect_equal(x$risks$brier[,1],as.numeric(1-surv_predict(fit,test,"survival",30)),ignore_attr=TRUE)
  bs <- surv_evaluate(fit,test,"brier",times=30,censoring_data=test)$estimate
  expect_equal(subset(x$performance,metric=="brier")$brier[1],bs)
  expect_output(print(x),"Bootstrap")
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(),add=TRUE)
  for (type in c("selection","variance","risk")) expect_invisible(plot(x,type=type))
})

test_that("one profile, one criterion, ties and one candidate are supported", {
  d <- survival::veteran
  f <- Surv(time,status) ~ age
  x <- surv_stability(f,d,d[1,,drop=FALSE],c(first="cox",second="cox"),30,
    metrics="cindex",B=3,folds=2,repeats=2)
  expect_true(all(x$ties))
  expect_true(all(x$choices=="first"))
  expect_equal(dim(x$risks$harrell),c(1L,3L))
  expect_equal(x$individual$between,0)
  expect_null(x$agreement)
  s <- surv_stability(f,d,d[1:2,],"cox",30,metrics="auc_probability",B=2,folds=2)
  expect_equal(s$selection$frequency,1)
  expect_equal(s$individual$between,c(0,0))
})

test_that("checkpoints can be extended but not mixed or corrupted", {
  d <- survival::veteran
  f <- Surv(time,status) ~ age + karno
  path <- tempfile()
  x <- surv_stability(f,d,d[1:2,],times=30,B=2,folds=2,checkpoint=path)
  y <- surv_stability(f,d,d[1:2,],times=30,B=3,folds=2,checkpoint=path)
  expect_equal(x$choices,y$choices[1:2,])
  expect_equal(y$risks,surv_stability(f,d,d[1:2,],times=30,B=3,folds=2)$risks)
  expect_error(surv_stability(f,d,d[1:2,],times=40,B=2,folds=2,checkpoint=path),"mismatch")
  file <- file.path(path,"draw-000001.rds")
  z <- readRDS(file)
  z$draw$risk[1] <- -1
  saveRDS(z,file)
  expect_error(surv_stability(f,d,d[1:2,],times=30,B=2,folds=2,checkpoint=path),"Invalid stability")
})

test_that("unsupported inputs do not silently reduce the comparison", {
  d <- survival::veteran
  f <- Surv(time,status) ~ age
  run <- function(m="cox",t=30,...) surv_stability(f,d,d,m,t,B=2,...)
  expect_error(run("svm_rank"),"probabilities")
  expect_error(run(t=c(30,60)),"one positive")
  expect_error(run(c("aft","aft")),"unique")
  expect_error(run(metrics=c("harrell","cindex")),"distinct")
  expect_error(run(params=list(bad=list())),"named list")
  expect_error(run(t=1e5),"follow-up")
  expect_error(run(t=.01,metrics="auc"),"Bootstrap draw 1")
  expect_error(run(evaluate=NA),"TRUE or FALSE")
})

test_that("parallel and serial selections use identical draws", {
  skip_on_cran()
  skip_if_not_installed("survlearning",minimum_version="0.3.7")
  d <- survival::veteran
  f <- survival::Surv(time,status) ~ age + karno
  x <- surv_stability(f,d,d[1:3,],times=30,B=3,folds=2)
  y <- surv_stability(f,d,d[1:3,],times=30,B=3,folds=2,workers=2)
  expect_equal(x$cv,y$cv)
  expect_equal(x$risks,y$risks)
})
