# Synthetic, offline fixtures: no shared preloaded session or example downloads.
nca_limits_state = function(){
  times = c(0, 0.5, 1, 2, 4, 8, 12, 24)
  good = c(0, 5, 9, 12, 10, 5, 2.5, 0.6)
  bad = good
  bad[times >= 8] = 2
  ds = data.frame(
    ID = rep(1:3, each=length(times)),
    TIME = rep(times, 3), NTIME = rep(times, 3),
    DV = c(bad, good, good*1.3),
    DOSE = 100, ROUTE = "extravascular", DOSE_NUM = 1)

  mod_yaml = system.file(package="ruminate", "templates", "NCA.yaml")
  MC = formods::FM_read_yaml(mod_yaml)[["MC"]]
  state = list(
    MOD_TYPE = "NCA", ID = "NCA", MOD_yaml_file = mod_yaml,
    shiny_token = "nca_acceptance_test",
    yaml = formods::FM_read_yaml(
      system.file(package="formods", "templates", "formods.yaml")),
    MC = MC,
    NCA = list(
      ana_cntr = 0,
      DSV = list(ds=list(synthetic=list(
        DS=ds, code=paste0("synthetic = ", paste(deparse(ds), collapse="\n"))))),
      nca_config = list(default=MC[["nca_config"]]),
      nca_parameters = NCA_fetch_np_meta(),
      mod_deps = list(package_code=paste0("library(", MC[["code"]][["packages"]], ")"))))
  state[["yaml"]][["FM"]][["logging"]][["console"]] = FALSE
  state = NCA_new_ana(state)
  ana = NCA_fetch_current_ana(state)
  mapping = list(
    col_id="ID", col_time="TIME", col_ntime="NTIME", col_conc="DV",
    col_dose="DOSE", col_route="ROUTE", col_cycle="DOSE_NUM",
    col_dur="N/A", col_analyte="N/A", col_group="", col_evid="")
  for(key in names(mapping)) ana[[key]] = mapping[[key]]
  ana[["dose_from"]] = "cols"
  ana[["include_units"]] = FALSE
  params = "cmax,auclast,half.life,aucinf.obs,aucpext.obs,aucpext.pred,cl.obs"
  ana[["intervals"]] = data.frame(
    start=0, stop=Inf, np_actual=params, np_text=params, delete=FALSE)
  NCA_set_current_ana(state, ana)
}

nca_limits_restore = function(options){
  # PKNCA 0.12.1 rejects its own NULL keep_interval_cols default when set.
  # None of the generated analysis options modify NULL-valued defaults.
  do.call(PKNCA::PKNCA.options, options[!vapply(options, is.null, logical(1))])
  expect_identical(PKNCA::PKNCA.options(), options)
}
