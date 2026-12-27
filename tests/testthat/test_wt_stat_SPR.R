
# ====== Test to confirm static and weighted transitional SPR are the same with constant recruitment and mortality

testthat::test_that(
  "Weighted transitional SPR equals static SPR under constant conditions",
  {

    # Simulation settings
    simyears <- 100
    minLL <- 355.6

    # Life-history parameters
    lhparms <- makeLH(N0 = 100,tmax = 30,Linf = 1349.5,K = 0.111,t0 = 0.065,LWalpha = -5.2147,LWbeta = 3.153)

    # Constant natural and fishing mortality
    cm <- matrix(rep(c(0, rep(0.18, lhparms$tmax)), simyears),
                 nrow = simyears,
                 byrow = TRUE)

    cf <- matrix(rep(c(0, rep(0.33, lhparms$tmax)), simyears),
                 nrow = simyears,
                 byrow = TRUE)

    # SPR parameters
    SPRdat <- makeSPR(FLR = "linear",FLRint = -1057029,FLRslope = 2777.08,
                      MatAge = 4,percF = c(0, 0, 0, rep(0.50, 27)),
                      percFSpawn = c(0, 0, 0, 0.24, 0.24, 0.53, rep(1.00, 24)))

    # Dynamic pool model with constant recruitment
    dpm_test <- dpmBH_MinLL(minLL = minLL,cf = cf,cm = cm,recruitment_type = "vector",
                            recv = rep(100, simyears),SPRdat = SPRdat,lhparms = lhparms,
                            simyears = simyears,species = "Striped Bass",group = "landlocked",
                            matchRicker = FALSE)

    # Static SPR from YPR model
    ypr_test <- yprBH_MinLL(minLL = minLL,cf = 0.33,cm = 0.18,SPRdat = SPRdat,
                            lhparms = lhparms,loi = c(400, 450, 500, 550) )

    # Extract wtSPR after equilibrium
    wtSPR <- dpm_test$sumbyYear |>
      dplyr::filter(year > 50) |>
      dplyr::pull(wtSPR)

    # Extract static SPR
    static_SPR <- ypr_test$SPR

    # Test equality
    testthat::expect_equal(wtSPR,
                           rep(static_SPR, length(wtSPR)),
                           tolerance = 1e-6)

  }
)

