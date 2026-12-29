library(ruminate)

if( Sys.getenv("ruminate_rxfamily_found") == "TRUE"){

  # These are the models in the CRAN release of nlmixr2lib (0.3.2). The
  # development version (used for the checks on github) has thousands of models
  # and more are being added. It would take hours to go through all of those.
  mks_models = c(
    "PK_1cmt", "PK_1cmt_des", "PK_2cmt", "PK_2cmt_des", "PK_2cmt_no_depot",
    "PK_2cmt_tdcl_des", "PK_3cmt", "PK_3cmt_des", "PK_2cmt_mAb_Davda_2014",
    "PK_double_sim_01", "PK_double_sim_10", "PK_double_sim_11",
    "igg_kim_2006", "phenylalanine_charbonneau_2021",
    "indirect_0cpt_transitEx",
    "indirect_1cpt_inhi_kin", "indirect_1cpt_inhi_kin_CLV",
    "indirect_1cpt_inhi_kin_r0rmaxcrmax",
    "indirect_1cpt_inhi_kout", "indirect_1cpt_inhi_kout_CLV",
    "indirect_1cpt_inhi_kout_r0rmaxcrmax",
    "indirect_1cpt_stim_kin", "indirect_1cpt_stim_kin_CLV",
    "indirect_1cpt_stim_kin_r0rmaxcrmax",
    "indirect_1cpt_stim_kout", "indirect_1cpt_stim_kout_CLV",
    "indirect_1cpt_stim_kout_r0rmaxcrmax",
    "indirect_circ_1cpt_inhi_kin_kin_t", "indirect_circ_1cpt_inhi_kin_kout_t",
    "indirect_circ_1cpt_inhi_kout_kin_t", "indirect_circ_1cpt_inhi_kout_kout_t",
    "indirect_circ_1cpt_stim_kin_kin_t", "indirect_circ_1cpt_stim_kin_kout_t",
    "indirect_circ_1cpt_stim_kout_kin_t", "indirect_circ_1cpt_stim_kout_kout_t",
    "indirect_prec_1cpt_inhi_CLV", "indirect_prec_1cpt_inhi_r0rmaxcrmax",
    "indirect_prec_1cpt_stim_CLV", "indirect_prec_1cpt_stim_r0rmaxcrmax",
    "CarlssonPetri_2021_liraglutide", "Cirincione_2017_exenatide",
    "Grimm_2023_gantenerumab", "Grimm_2023_trontinemab",
    "Kovalenko_2020_dupilumab", "Kyhl_2016_nalmefene",
    "Soehoel_2022_tralokinumab", "Xie_2019_agomelatine",
    "Zhu_2017_lebrikizumab",
    "oncology_sdm_lobo_2002", "oncology_xenograft_simeoni_2004",
    "tgi_no_sat_Koch", "tgi_no_sat_expo", "tgi_no_sat_linear",
    "tgi_no_sat_powerLaw", "tgi_sat_Gompertz", "tgi_sat_VonBertalanffy",
    "tgi_sat_genLogistic", "tgi_sat_genVonBertalanffy", "tgi_sat_logistic")

  test_that("mk_subjects() works with the models in nlmixr2lib", {
    library(nlmixr2lib)
    library(rxode2)
    nsub = 3

    # Models can be renamed or removed between versions of nlmixr2lib. If most of
    # them are gone the list above needs to be updated.
    model_names = intersect(mks_models, nlmixr2lib::modeldb[["name"]])
    expect_gt(length(model_names), length(mks_models)/2)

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
}
