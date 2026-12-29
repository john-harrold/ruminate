library(ruminate)

if( Sys.getenv("ruminate_rxfamily_found") == "TRUE"){

  test_that("mk_subjects() works with the models in nlmixr2lib", {
    library(nlmixr2lib)
    library(rxode2)
    nsub = 3

    # Models can be renamed or removed between versions of nlmixr2lib. If most of
    # them are gone the list in helper-nlmixr2lib.R needs to be updated.
    model_names = intersect(nlmixr2lib_cran_models, nlmixr2lib::modeldb[["name"]])
    expect_gt(length(model_names), length(nlmixr2lib_cran_models)/2)

    # Builds a model and creates subjects for it
    mk_model_subjects = function(model_name){
      mobj      = suppressMessages(nlmixr2lib::modellib(name = model_name))
      mobj      = suppressMessages(rxode2(mobj))
      rxdetails = ruminate::fetch_rxinfo(mobj)

      # Making sure there is iiv
      if(length(rxdetails[["elements"]][["iiv"]])==0){
        mobj = tryCatch(
          suppressMessages(addEta(mobj, c( rxdetails[["elements"]][["population"]][1]))),
          error = function(e){
            # addEta() fails when there is a NULL in the model (for example
            # units = list(dosing=NULL)). For those models we add a separate
            # parameter with iiv the same way it is done in rx2other().
            suppressMessages(
              mobj |>
                rxode2::model({POP_RUMINATE <- exp(TV_RUMINATE + ETA.RUMINATE)}, append=TRUE) |>
                rxode2::ini(TV_RUMINATE <- 0.1))
          })
      }

      # Adding default values for covariates
      covs = NULL
      if(length(rxdetails[["elements"]][["covariates"]]) > 0){
        covs = list()
        for(cname in rxdetails[["elements"]][["covariates"]]){
          covs[[cname]] = list(
               type     = "fixed",
               values   = c(1))
        }
      }

      suppressMessages(mk_subjects(object=mobj, covs = covs, nsub=nsub))
    }

    for(model_name in model_names){
      # Errors are reported as a failure with the name of the model. This way a
      # problem with one model doesn't prevent the others from being tested.
      mks_res = tryCatch(
        mk_model_subjects(model_name),
        error = function(e){ list(isgood = FALSE, msgs = conditionMessage(e)) })

      expect_true(mks_res[["isgood"]],
        info = paste0(model_name, ": ", paste0(mks_res[["msgs"]], collapse="\n")))
    }
  })

  test_that("mk_subjects() reports models without compartments", {
    # This has an output but nothing to dose into
    algebraic_model = function(){
      ini({
        TV_E0  <- 1
        ETA.E0 ~ 0.1
        ADD_SD <- 0.1
      })
      model({
        E0  <- TV_E0*exp(ETA.E0)
        EFF <- E0*exp(-0.1*t)
        EFF ~ add(ADD_SD)
      })
    }
    object  = suppressMessages(rxode2::rxode2(algebraic_model))
    mks_res = suppressMessages(mk_subjects(object=object, nsub=3))
    expect_false(mks_res[["isgood"]])
    expect_null(mks_res[["subjects"]])
    expect_match(mks_res[["msgs"]], "No states/compartments were found in the model", all=FALSE)
  })

  test_that("mk_subjects() works when every subject has the same parameters", {
    # Without variability or outputs rxode2 returns the parameters once instead
    # of once for each subject.
    no_output_model = function(){
      ini({ TV_KEL <- 0.1 })
      model({
        KEL           <- TV_KEL
        d/dt(central) <- -KEL*central
      })
    }
    object = suppressMessages(rxode2::rxode2(no_output_model))
    for(nsub in c(1, 3)){
      mks_res = suppressMessages(mk_subjects(object=object, nsub=nsub))
      expect_true(mks_res[["isgood"]])
      expect_identical(mks_res[["subjects"]][["id"]],     seq_len(nsub))
      expect_equal(    mks_res[["subjects"]][["TV_KEL"]], rep(0.1, nsub))
    }
  })
}
