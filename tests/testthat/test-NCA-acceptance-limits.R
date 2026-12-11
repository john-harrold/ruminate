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

nca_limits_options = function(state, r2=0.01, span=0.01, pext=99){
  ana = NCA_fetch_current_ana(state)
  ana[["nca_config"]][["min_hl_r_squared"]][["value"]] = r2
  ana[["nca_config"]][["min_span_ratio"]][["value"]] = span
  ana[["nca_config"]][["max_aucinf_pext"]][["value"]] = pext
  NCA_set_current_ana(state, ana)
}

nca_limits_run = function(state, component="nca"){
  # Isolated criteria intentionally use permissive values that PKNCA warns
  # are unusual (for example a span ratio below 2).
  state = suppressWarnings(run_nca_components(state, components=component, verbose=FALSE))
  ana = NCA_fetch_current_ana(state)
  expect_true(ana[["isgood"]], info=paste(ana[["msgs"]], collapse="\n"))
  state
}

nca_limits_result = function(state, object="res"){
  NCA_fetch_current_ana(state)[["objs"]][[object]][["value"]]
}

nca_limits_conc = function(x){
  if("as_PKNCAconc" %in% getNamespaceExports("PKNCA")){
    return(as.data.frame(getExportedValue("PKNCA", "as_PKNCAconc")(x)))
  }
  if(inherits(x, "PKNCAresults")) x = x[["data"]]
  as.data.frame(x[["conc"]])
}

nca_limits_rows = function(res){
  df = as.data.frame(res)
  df = df[order(df[["ID"]], df[["start"]], df[["end"]], df[["PPTESTCD"]]), ]
  rownames(df) = NULL
  df
}

nca_limits_restore = function(options){
  # PKNCA 0.12.1 rejects its own NULL keep_interval_cols default when set.
  # None of the generated analysis options modify NULL-valued defaults.
  do.call(PKNCA::PKNCA.options, options[!vapply(options, is.null, logical(1))])
  expect_identical(PKNCA::PKNCA.options(), options)
}

nca_limits_reference = function(state){
  ana = NCA_fetch_current_ana(state)
  res = PKNCA::pk.nca(ana[["objs"]][["data"]][["value"]])
  res = PKNCA::exclude(res, FUN=PKNCA::exclude_nca_min.hl.r.squared(
    ana[["nca_config"]][["min_hl_r_squared"]][["value"]]))
  res = PKNCA::exclude(res, FUN=PKNCA::exclude_nca_span.ratio(
    ana[["nca_config"]][["min_span_ratio"]][["value"]]))
  res = PKNCA::exclude(res, FUN=PKNCA::exclude_nca_max.aucinf.pext(
    ana[["nca_config"]][["max_aucinf_pext"]][["value"]]))
  # Older PKNCA uses different labels for the same independent numeric gates.
  for(pair in list(c("Half-life r-squared", "r.squared"),
                   c("Span ratio", "span.ratio"),
                   c("AUC percent extrapolated", "aucpext"))){
    res[["result"]][["exclude"]] = gsub(pair[1], pair[2],
      res[["result"]][["exclude"]], fixed=TRUE)
  }
  res
}

nca_limits_apply = function(state, calc){
  ana = NCA_fetch_current_ana(nca_builder(state))
  env = new.env(parent=globalenv())
  env[[ana[["objs"]][["res_calc"]][["name"]]]] = calc
  env[[ana[["objs"]][["data"]][["name"]]]] = ana[["objs"]][["data"]][["value"]]
  code = strsplit(ana[["code_components"]][["code_ana_only"]],
                  "# Applying the NCA acceptance limits", fixed=TRUE)[[1]][2]
  code = strsplit(code, "# Return analysis objects", fixed=TRUE)[[1]][1]
  eval(parse(text=code), envir=env)
  env[[ana[["objs"]][["res"]][["name"]]]]
}

test_that("each acceptance limit independently excludes its dependent results", {
  old_options = PKNCA::PKNCA.options()
  on.exit(nca_limits_restore(old_options))
  for(criterion in c("r2", "span", "pext")){
    opts = list(r2=0.01, span=0.01, pext=99)
    opts[[criterion]] = switch(criterion, r2=0.9, span=2, pext=20)
    state = do.call(nca_limits_options, c(list(state=nca_limits_state()), opts))
    state = nca_limits_run(state)
    res = nca_limits_result(state)
    raw = as.data.frame(res)
    hl = raw[raw[["ID"]] == 1 & raw[["PPTESTCD"]] == "half.life", ]
    auc = raw[raw[["ID"]] == 1 & raw[["PPTESTCD"]] == "aucinf.obs", ]
    reason = switch(criterion, r2="r.squared < 0.9",
                     span="span.ratio < 2", pext="aucpext > 20")
    expect_match(auc[["exclude"]], reason, fixed=TRUE)
    if(criterion == "pext"){
      expect_true(is.na(hl[["exclude"]]))
    } else {
      expect_match(hl[["exclude"]], reason, fixed=TRUE)
    }
    expect_true(all(is.na(raw[["exclude"]][raw[["ID"]] != 1])))
    expect_true(all(is.na(raw[["exclude"]][raw[["PPTESTCD"]] %in% c("cmax", "auclast")])))
    expect_equal(nca_limits_rows(res), nca_limits_rows(nca_limits_reference(state)))
    expect_equal(raw[["PPORRES"]], as.data.frame(
      PKNCA::pk.nca(NCA_fetch_current_ana(state)[["objs"]][["data"]][["value"]]))[["PPORRES"]])
  }
})

test_that("combined acceptance limits preserve numbers and affect summaries", {
  old_options = PKNCA::PKNCA.options()
  on.exit(nca_limits_restore(old_options))
  state = nca_limits_run(nca_limits_state())
  res = nca_limits_result(state)
  raw = as.data.frame(res)
  reason = raw[["exclude"]][raw[["ID"]] == 1 & raw[["PPTESTCD"]] == "aucinf.obs"]
  for(text in c("r.squared < 0.9", "span.ratio < 2", "aucpext > 20")){
    expect_match(reason, text, fixed=TRUE)
  }
  expect_true(all(is.finite(raw[["PPORRES"]][raw[["ID"]] == 1 &
    raw[["PPTESTCD"]] %in% c("half.life", "aucinf.obs")])))
  expect_equal(as.data.frame(summary(res)),
               as.data.frame(summary(nca_limits_reference(state))))
  # A manually excluded reference checks summary behavior independently of
  # the acceptance factories and the generated code.
  manual = PKNCA::pk.nca(NCA_fetch_current_ana(state)[["objs"]][["data"]][["value"]])
  manual = PKNCA::exclude(manual, reason="test reference",
    mask=as.data.frame(manual)[["ID"]] == 1 &
      as.data.frame(manual)[["PPTESTCD"]] %in% PKNCA::get.parameter.deps("half.life"))
  expect_equal(as.data.frame(summary(res)), as.data.frame(summary(manual)))
})

test_that("individual tables distinguish exclusions from uncalculated values", {
  old_options = PKNCA::PKNCA.options()
  on.exit(nca_limits_restore(old_options))
  for(units in c(FALSE, TRUE)){
    state = nca_limits_state()
    ana = NCA_fetch_current_ana(state)
    ana[["include_units"]] = units
    state = nca_limits_run(NCA_set_current_ana(state, ana))
    # Explicit exclusions make this a table regression independent of whether
    # nca_builder applies automatic acceptance limits.
    res = PKNCA::pk.nca(NCA_fetch_current_ana(state)[["objs"]][["data"]][["value"]])
    raw = as.data.frame(res)
    res = PKNCA::exclude(res, reason="prior review",
      mask=raw[["PPTESTCD"]] == "half.life")
    res[["result"]][["PPORRES"]][raw[["ID"]] == 2 & raw[["PPTESTCD"]] == "cmax"] = NA_real_
    res[["result"]][["PPORRES"]][raw[["ID"]] == 2 & raw[["PPTESTCD"]] == "half.life"] = NA_real_
    res[["result"]][["exclude"]][raw[["ID"]] == 3 & raw[["PPTESTCD"]] == "cmax"] = ""
    original = as.data.frame(res)
    tabs = mk_table_nca_params(res, nps=NCA_fetch_np_meta()[["summary"]])
    expect_true(tabs[["isgood"]])
    expect_equal(tabs[["raw_nca"]], original)
    expect_equal(as.data.frame(res), original)
    body = tabs[["one_body"]]
    expect_equal(nrow(body), 3L)
    expect_equal(as.character(body[["half.life:[0,inf]"]]), c("Excluded", "NC", "Excluded"))
    # The reasons for exclusion are available as a note for the table
    expect_equal(tabs[["notes"]], list(
      Excluded="excluded from summary statistics (prior review)"))
    expect_true(all(vapply(tabs[["tables"]], function(tab){
      "Excluded" %in% tab[["notes"]]}, logical(1))))
    expect_equal(body[["cmax:[0,inf]"]][body[["ID"]] == 2], "NC")
    expect_false(body[["cmax:[0,inf]"]][body[["ID"]] == 3] %in% c("NC", "Excluded"))
    rpt = nca_append_report_tbls(
      rpt=list(summary=list(), sheets=list()), stres=tabs,
      rpttype="xlsx", tab_id="individual")
    expect_true(rpt[["isgood"]])
    expect_equal(rpt[["rpt"]][["sheets"]][["individual"]], body)
  }
})

test_that("downloaded analysis code executes the same acceptance rules", {
  old_options = PKNCA::PKNCA.options()
  on.exit(nca_limits_restore(old_options))
  state = nca_limits_run(nca_limits_state())
  ana = NCA_fetch_current_ana(state)
  # Execute the standalone download, including its declared package setup,
  # dataset construction, figures and tables, not just function names in text.
  env = new.env(parent=globalenv())
  env[["NCA_nps"]] = NCA_fetch_np_meta()[["summary"]]
  env[["rpt"]] = NULL
  # Existing plot code emits unrelated ggplot/dplyr compatibility warnings.
  suppressWarnings(eval(parse(text=ana[["code_sa"]]), envir=env))
  res = env[[ana[["objs"]][["res"]][["name"]]]]
  expect_equal(nca_limits_rows(res), nca_limits_rows(nca_limits_reference(state)))
  tabs = env[[ana[["objs"]][["tb_ind_params"]][["name"]]]]
  expect_true("Excluded" %in% as.matrix(tabs[["one_body"]]))
  # Each unique reason is listed once in the note
  expect_equal(tabs[["notes"]][["Excluded"]],
    "excluded from summary statistics (aucpext > 20; r.squared < 0.9; span.ratio < 2)")
  # Tables without exclusions have no note
  relaxed = nca_limits_run(nca_limits_options(nca_limits_state()))
  tabs = mk_table_nca_params(nca_limits_result(relaxed), nps=NCA_fetch_np_meta()[["summary"]])
  expect_length(tabs[["notes"]], 0)
  expect_false("Excluded" %in% unlist(lapply(tabs[["tables"]], function(tab) tab[["notes"]])))
})

test_that("manual updates and reset never accumulate acceptance reasons", {
  old_options = PKNCA::PKNCA.options()
  on.exit(nca_limits_restore(old_options))
  state = nca_limits_run(nca_limits_state())
  initial = nca_limits_rows(nca_limits_result(state))
  for(i in 1:2){
    state = nca_limits_run(state, "nca_update")
    expect_equal(nca_limits_rows(nca_limits_result(state)), initial)
  }
  # Include a specified terminal fit, exclude a point from another fit, and
  # censor a point. These remain concentration-input flags, not result flags.
  ana = NCA_fetch_current_ana(state)
  ds = ana[["objs"]][["ds"]][["value"]]
  ana[["manual_ds_flags"]] = data.frame(
    key=c(ds[["rmnt_key"]][ds[["ID"]] == 1 & ds[["TIME"]] %in% c(4, 8, 12)],
          ds[["rmnt_key"]][ds[["ID"]] == 2 & ds[["TIME"]] == 24],
          ds[["rmnt_key"]][ds[["ID"]] == 3 & ds[["TIME"]] == 0.5]),
    flag=c(rep("hlin", 3), "hlex", "censor"), note="test selection")
  state = nca_limits_run(NCA_set_current_ana(state, ana), "nca_update")
  updated = nca_limits_result(state)
  # Compare with a fresh full run of the same selected-point inputs.
  fresh = nca_limits_run(state)
  expect_equal(nca_limits_rows(updated), nca_limits_rows(nca_limits_result(fresh)))
  conc = nca_limits_conc(updated)
  expect_equal(sum(conc[["rmnt_hlin"]] %in% TRUE), 3L)
  expect_equal(sum(conc[["rmnt_hlex"]] %in% TRUE), 1L)
  expect_equal(sum(!is.na(conc[["rmnt_cens"]])), 1L)
  state = nca_limits_run(NCA_reset_manual_flags(state), "nca_update")
  expect_equal(nca_limits_rows(nca_limits_result(state)), initial)
  # Relaxing limits must remove old reasons, not retain them from the last run.
  state = nca_limits_run(nca_limits_options(state), "nca_update")
  expect_true(all(is.na(as.data.frame(nca_limits_result(state))[["exclude"]])))
})

test_that("reviewer exclusions are kept separately and survive updates", {
  old_options = PKNCA::PKNCA.options()
  on.exit(nca_limits_restore(old_options))
  state = nca_limits_state()
  ana = NCA_fetch_current_ana(state)
  # Reviewer exclusions are stored with the analysis, not inferred from the
  # reasons found in previous results.
  ana[["manual_res_flags"]] = data.frame(
    ID=3, PPTESTCD="cmax", reason="independent review; second opinion")
  state = nca_limits_run(NCA_set_current_ana(state, ana))
  expect_match(NCA_fetch_current_ana(state)[["code_components"]][["code_ana_only"]],
               "# Applying reviewer exclusions", fixed=TRUE)
  # The calculation object never holds acceptance or reviewer reasons
  expect_true(all(is.na(as.data.frame(nca_limits_result(state, "res_calc"))[["exclude"]])))
  for(i in 1:2){
    state = nca_limits_run(state, "nca_update")
    raw = as.data.frame(nca_limits_result(state))
    expect_equal(raw[["exclude"]][raw[["ID"]] == 3 & raw[["PPTESTCD"]] == "cmax"],
                 "independent review; second opinion")
    expect_false(any(grepl("r.squared.*r.squared", raw[["exclude"]])))
    expect_false(any(grepl("span.ratio.*span.ratio", raw[["exclude"]])))
    expect_false(any(grepl("aucpext.*aucpext", raw[["exclude"]])))
  }
  state = nca_limits_run(nca_limits_options(state), "nca_update")
  raw = as.data.frame(nca_limits_result(state))
  expect_equal(sum(!is.na(raw[["exclude"]])), 1L)
  ana = NCA_fetch_current_ana(state)
  ds = ana[["objs"]][["ds"]][["value"]]
  ana[["manual_ds_flags"]] = data.frame(
    key=ds[["rmnt_key"]][ds[["ID"]] == 1 & ds[["TIME"]] == 24],
    flag="hlex", note="update another subject")
  state = nca_limits_run(NCA_set_current_ana(state, ana), "nca_update")
  raw = as.data.frame(nca_limits_result(state))
  expect_equal(raw[["exclude"]][raw[["ID"]] == 3 & raw[["PPTESTCD"]] == "cmax"],
               "independent review; second opinion")
  # A missing identifying value applies the reason to every matching result
  ana = NCA_fetch_current_ana(state)
  ana[["manual_res_flags"]] = data.frame(
    ID=NA, PPTESTCD="cmax", reason="all cmax")
  state = nca_limits_run(NCA_set_current_ana(state, ana), "nca_update")
  raw = as.data.frame(nca_limits_result(state))
  expect_equal(raw[["exclude"]][raw[["PPTESTCD"]] == "cmax"], rep("all cmax", 3))
  # Removing the reviewer exclusions removes the reasons and the code
  ana = NCA_fetch_current_ana(state)
  ana[["manual_res_flags"]] = data.frame()
  state = nca_limits_run(NCA_set_current_ana(state, ana), "nca_update")
  expect_true(all(is.na(as.data.frame(nca_limits_result(state))[["exclude"]])))
  expect_no_match(NCA_fetch_current_ana(state)[["code_components"]][["code_ana_only"]],
                  "reviewer exclusions", fixed=TRUE)
  # Columns that are not in the results are reported, not ignored
  ana = NCA_fetch_current_ana(state)
  ana[["manual_res_flags"]] = data.frame(NOT_A_COLUMN=1, reason="bad")
  state = suppressWarnings(run_nca_components(NCA_set_current_ana(state, ana),
                                               "nca", verbose=FALSE))
  ana = NCA_fetch_current_ana(state)
  expect_false(ana[["isgood"]])
  expect_true(any(grepl("Reviewer exclusions need a reason column", ana[["msgs"]], fixed=TRUE)))
})

test_that("gate-only diagnostics do not become requested output parameters", {
  old_options = PKNCA::PKNCA.options()
  on.exit(nca_limits_restore(old_options))
  for(branch in c("obs", "pred")){
    state = nca_limits_options(nca_limits_state(), pext=20)
    ana = NCA_fetch_current_ana(state)
    requested = paste0("aucinf.", branch)
    ana[["intervals"]][["np_actual"]] = requested
    ana[["intervals"]][["np_text"]] = requested
    state = nca_limits_run(NCA_set_current_ana(state, ana))
    ana = NCA_fetch_current_ana(state)
    res = nca_limits_result(state)
    raw = as.data.frame(res)
    diagnostic = raw[["PPTESTCD"]] %in% c(paste0("aucpext.", branch),
                                         paste0("aucpext.inf.", branch))
    expect_true(any(diagnostic))
    expect_true(any(!is.na(raw[["exclude"]][raw[["ID"]] == 1 &
      raw[["PPTESTCD"]] == requested])))
    if("filter_requested" %in% names(formals(utils::getS3method("as.data.frame", "PKNCAresults")))){
      expect_equal(unique(as.data.frame(res, filter_requested=TRUE)[["PPTESTCD"]]), requested)
    }
    smry = as.data.frame(summary(res))
    expect_false(any(grepl("aucpext", names(smry), fixed=TRUE)))
    # Extra diagnostics must not change the estimates of the original request.
    original = as.data.frame(PKNCA::pk.nca(ana[["objs"]][["data"]][["value"]]))
    compared = merge(original, raw, by=c("ID", "start", "end", "PPTESTCD"))
    expect_equal(nrow(compared), nrow(original))
    expect_equal(compared[["PPORRES.x"]], compared[["PPORRES.y"]])
    # The individual table API supports metadata supplied by the caller too.
    nps = NCA_fetch_np_meta()[["summary"]]
    if(!requested %in% nps[["parameter"]]){
      nps = rbind(nps, data.frame(parameter=requested, text=requested, md=requested,
                                  latex=requested, description=requested))
    }
    tabs = mk_table_nca_params(res, nps=nps)
    expect_true(tabs[["isgood"]])
    expect_equal(ncol(tabs[["one_body"]]), 2L)
    expect_true("Excluded" %in% as.matrix(tabs[["one_body"]]))
    expect_equal(tabs[["raw_nca"]], raw)
    ana[["tab_view"]] = "tb_nca_raw"
    audit = NCA_fetch_current_obj(NCA_set_current_ana(state, ana), "table")
    expect_equal(audit[["df"]], raw)
    expect_match(audit[["notes"]], "includes dependency and acceptance diagnostics", fixed=TRUE)
  }
})

test_that("precise extrapolation limits are branch-specific across groups", {
  old_options = PKNCA::PKNCA.options()
  on.exit(nca_limits_restore(old_options))
  state = nca_limits_state()
  ds = state[["NCA"]][["DSV"]][["ds"]][["synthetic"]][["DS"]]
  state[["NCA"]][["DSV"]][["ds"]][["synthetic"]][["DS"]] =
    rbind(transform(ds, COHORT="A"), transform(ds, COHORT="B"))
  ana = NCA_fetch_current_ana(state)
  ana[["col_group"]] = "COHORT"
  state = nca_limits_run(nca_limits_options(NCA_set_current_ana(state, ana),
                                            pext=20.123456789))
  calc = nca_limits_result(state, "res_calc")
  for(branch in c("obs", "pred")){
    raw = as.data.frame(calc)
    diags = grepl("^aucpext\\.(inf\\.)?(obs|pred)$", raw[["PPTESTCD"]])
    raw[["PPORRES"]][diags] = 10
    target = raw[["ID"]] == 1 & raw[["COHORT"]] == "A"
    selected = raw[["PPTESTCD"]] %in% c(paste0("aucpext.", branch),
                                        paste0("aucpext.inf.", branch))
    raw[["PPORRES"]][target & selected] = 21
    calc[["result"]] = raw
    res = nca_limits_apply(state, calc)
    out = as.data.frame(res)
    affected = out[["PPTESTCD"]] %in% PKNCA::get.parameter.deps(paste0("aucinf.", branch))
    expect_true(all(!is.na(out[["exclude"]][target & affected])))
    expect_true(all(is.na(out[["exclude"]][!(target & affected)])))
    expect_equal(out[["PPORRES"]], raw[["PPORRES"]])
    expect_true(all(grepl("aucpext > 20.123456789", out[["exclude"]][target & affected], fixed=TRUE)))
    smry = as.data.frame(summary(res))
    # 0.10.2 omits the per-parameter N suffix. Its mean must still omit the
    # excluded value of 21, leaving the two values of 10 in cohort A.
    expect_match(smry[[paste0("aucpext.", branch)]][smry[["COHORT"]] == "A"], "10.0", fixed=TRUE)
    expect_equal(sum(out[["COHORT"]] == "A" & selected & is.na(out[["exclude"]])), 2L)
    if(utils::packageVersion("PKNCA") >= "0.12.1"){
      expect_match(smry[[paste0("aucpext.", branch)]][smry[["COHORT"]] == "A"], "n=2", fixed=TRUE)
    }
    expect_false(grepl("n=", smry[[paste0("aucpext.", branch)]][smry[["COHORT"]] == "B"], fixed=TRUE))
  }
})

test_that("acceptance comparisons are strict and use exact configured limits", {
  old_options = PKNCA::PKNCA.options()
  on.exit(nca_limits_restore(old_options))
  for(criterion in c("r2", "span", "pext")){
    limit = switch(criterion, r2=0.9123456789123456, span=2.1234567891234567,
                    pext=20.123456789123456)
    opts = list(r2=0.01, span=0.01, pext=99)
    opts[[criterion]] = limit
    state = do.call(nca_limits_options, c(list(state=nca_limits_state()), opts))
    state = nca_limits_run(state)
    calc = nca_limits_result(state, "res_calc")
    parameter = switch(criterion, r2="r.squared", span="span.ratio",
                        pext="aucpext.obs")
    # Set unrelated diagnostics to acceptable values, then exercise a single
    # diagnostic around the exact boundary, with the other profiles as controls.
    raw = as.data.frame(calc)
    raw[["PPORRES"]][raw[["PPTESTCD"]] == "r.squared"] = 1
    raw[["PPORRES"]][raw[["PPTESTCD"]] == "adj.r.squared"] = 0
    raw[["PPORRES"]][raw[["PPTESTCD"]] == "span.ratio"] = 100
    raw[["PPORRES"]][grepl("^aucpext\\.", raw[["PPTESTCD"]])] = 1
    for(delta in c(0, -1e-8, 1e-8)){
      target = raw[["ID"]] == 1 & raw[["PPTESTCD"]] == parameter
      raw[["PPORRES"]][target] = limit + delta
      calc[["result"]] = raw
      out = as.data.frame(nca_limits_apply(state, calc))
      affected = out[["ID"]] == 1 & out[["PPTESTCD"]] ==
        if(criterion == "pext") "aucinf.obs" else "half.life"
      failed = if(criterion == "pext") delta > 0 else delta < 0
      expect_equal(!is.na(out[["exclude"]][affected]), failed)
      if(failed){
        label = format(limit, digits=15, trim=TRUE)
        if(!identical(as.numeric(label), limit)) label = deparse(limit, control="digits17")
        name = if(criterion == "pext") "aucpext" else parameter
        expect_match(out[["exclude"]][affected],
                     paste(name, if(criterion == "pext") ">" else "<", label), fixed=TRUE)
      }
      expect_true(all(is.na(out[["exclude"]][out[["ID"]] != 1])))
    }
  }
})

test_that("fit failures do not block later updates or erase reviewer exclusions", {
  old_options = PKNCA::PKNCA.options()
  on.exit(nca_limits_restore(old_options))
  state = nca_limits_options(nca_limits_state())
  ana = NCA_fetch_current_ana(state)
  ana[["manual_res_flags"]] = data.frame(
    ID=2, PPTESTCD=c("half.life", "aucinf.pred"), reason="independent reviewer")
  state = nca_limits_run(NCA_set_current_ana(state, ana))
  ana = NCA_fetch_current_ana(state)
  ds = ana[["objs"]][["ds"]][["value"]]
  flags = data.frame(
    key=ds[["rmnt_key"]][ds[["ID"]] == 2 & ds[["TIME"]] >= 2],
    flag="hlex", note="too few terminal points")
  ana[["manual_ds_flags"]] = flags
  state = nca_limits_run(NCA_set_current_ana(state, ana), "nca_update")
  raw = as.data.frame(nca_limits_result(state, "res_calc"))
  expect_match(raw[["exclude"]][raw[["ID"]] == 2 & raw[["PPTESTCD"]] == "half.life"],
               "Too few points", fixed=TRUE)
  out = as.data.frame(nca_limits_result(state))
  expect_match(out[["exclude"]][out[["ID"]] == 2 & out[["PPTESTCD"]] == "half.life"],
               "independent reviewer", fixed=TRUE)
  table = mk_table_nca_params(nca_limits_result(state), nps=NCA_fetch_np_meta()[["summary"]])
  expect_equal(table[["one_body"]][["half.life:[0,inf]"]][table[["one_body"]][["ID"]] == 2], "NC")
  flags = rbind(flags, data.frame(
    key=ds[["rmnt_key"]][ds[["ID"]] == 1 & ds[["TIME"]] == 24],
    flag="hlex", note="another subject"))
  ana = NCA_fetch_current_ana(state)
  ana[["manual_ds_flags"]] = flags
  state = nca_limits_run(NCA_set_current_ana(state, ana), "nca_update")
  for(i in 1:2){
    # Repeated updates give the same results as a full run
    state = nca_limits_run(state, "nca_update")
    fresh = nca_limits_run(state)
    expect_equal(nca_limits_rows(nca_limits_result(state)),
                 nca_limits_rows(nca_limits_result(fresh)))
  }
  # Repair the failed fit. Its automatic reason must disappear, but the
  # reviewer reason still applies to that profile/interval/parameter.
  ana = NCA_fetch_current_ana(state)
  ana[["manual_ds_flags"]] = flags[flags[["note"]] == "another subject", ]
  state = nca_limits_run(NCA_set_current_ana(state, ana), "nca_update")
  out = as.data.frame(nca_limits_result(state))
  expect_equal(out[["exclude"]][out[["ID"]] == 2 & out[["PPTESTCD"]] == "half.life"],
               "independent reviewer")
})

test_that("generated workflows leave caller sentinel objects unchanged", {
  old_options = PKNCA::PKNCA.options()
  on.exit(nca_limits_restore(old_options))
  state = nca_limits_run(nca_limits_state())
  ana = NCA_fetch_current_ana(state)
  sentinel_names = c("ridx", "parameter", "diagnostic",
    "intervals", "branch", "diagnostics", "dependencies", "needed", "requested",
    "option")
  sentinels = setNames(lapply(sentinel_names, function(name) list(keep=name)),
                       sentinel_names)
  env = list2env(sentinels, parent=globalenv())
  for(i in 1:2){
    suppressWarnings(eval(parse(text=ana[["code_sa"]]), envir=env))
    expect_identical(mget(sentinel_names, envir=env, inherits=FALSE), sentinels)
    suppressWarnings(eval(parse(text=ana[["code_components"]][["code_update_ana"]]), envir=env))
    expect_identical(mget(sentinel_names, envir=env, inherits=FALSE), sentinels)
    expect_equal(nca_limits_rows(env[[ana[["objs"]][["res"]][["name"]]]]),
                 nca_limits_rows(nca_limits_result(state)))
  }
})

test_that("span acceptance is a numeric fractional setting", {
  old_options = PKNCA::PKNCA.options()
  on.exit(nca_limits_restore(old_options))
  state = nca_limits_state()
  expect_identical(state[["MC"]][["nca_config"]][["min_span_ratio"]][["type"]], "numeric")
  state = nca_limits_run(nca_limits_options(state, span=2.125))
  res = nca_limits_result(state)
  expect_identical(res[["data"]][["options"]][["min.span.ratio"]], 2.125)
  expect_equal(nca_limits_rows(res), nca_limits_rows(nca_limits_reference(state)))
})

test_that("results without a previous calculation are fully recalculated on update", {
  old_options = PKNCA::PKNCA.options()
  on.exit(nca_limits_restore(old_options))
  state = nca_limits_run(nca_limits_state())
  ana = NCA_fetch_current_ana(state)
  ds = ana[["objs"]][["ds"]][["value"]]
  ana[["manual_ds_flags"]] = data.frame(
    key=ds[["rmnt_key"]][ds[["ID"]] == 1 & ds[["TIME"]] == 24],
    flag="hlex", note="retained saved selection")
  # Results retained from before acceptance limits were applied have no
  # calculation object. The update runs the full calculation instead of
  # failing, and the manual selections are applied.
  for(legacy in list(NULL, "not a PKNCA result")){
    ana[["objs"]][["res_calc"]][["value"]] = legacy
    if(is.null(legacy)) ana[["objs"]][["res_calc"]] = NULL
    state = nca_limits_run(NCA_set_current_ana(state, ana), "nca_update")
    ana = NCA_fetch_current_ana(state)
    expect_true(ana[["isfresh"]])
    expect_s3_class(nca_limits_result(state, "res_calc"), "PKNCAresults")
    conc = nca_limits_conc(nca_limits_result(state))
    expect_equal(sum(conc[["rmnt_hlex"]] %in% TRUE), 1L)
    expect_equal(nca_limits_rows(nca_limits_result(state)),
                 nca_limits_rows(nca_limits_result(nca_limits_run(state))))
  }
})

test_that("missing diagnostics remain unevaluated without losing prior reasons", {
  old_options = PKNCA::PKNCA.options()
  on.exit(nca_limits_restore(old_options))
  state = nca_limits_run(nca_limits_options(nca_limits_state(), pext=20))
  for(parameter in c("r.squared", "span.ratio", "aucpext.obs", "aucpext.pred")){
    for(missing_row in c(FALSE, TRUE)){
      calc = nca_limits_result(state, "res_calc")
      raw = as.data.frame(calc)
      diagnostic = raw[["ID"]] == 1 & raw[["PPTESTCD"]] == parameter
      target = raw[["ID"]] == 1 & raw[["PPTESTCD"]] ==
        if(parameter %in% c("r.squared", "span.ratio")) "half.life" else
          sub("aucpext", "aucinf", parameter)
      raw[["exclude"]][target] = "prior fit failure"
      if(missing_row){
        raw = raw[!diagnostic, ]
      } else {
        raw[["PPORRES"]][diagnostic] = NA_real_
      }
      calc[["result"]] = raw
      out = as.data.frame(nca_limits_apply(state, calc))
      reason = out[["exclude"]][out[["ID"]] == 1 & out[["PPTESTCD"]] ==
        if(parameter %in% c("r.squared", "span.ratio")) "half.life" else
          sub("aucpext", "aucinf", parameter)]
      expect_match(reason, "prior fit failure", fixed=TRUE)
      expect_match(reason, paste("Acceptance not evaluated: missing", parameter), fixed=TRUE)
      expect_true(all(is.na(out[["exclude"]][out[["ID"]] != 1])))
    }
  }
})

test_that("diagnostic aliases are supported but duplicates are rejected", {
  old_options = PKNCA::PKNCA.options()
  on.exit(nca_limits_restore(old_options))
  state = nca_limits_run(nca_limits_options(nca_limits_state(), pext=20))
  calc = nca_limits_result(state, "res_calc")
  raw = as.data.frame(calc)
  # Test recognition without requiring the installed PKNCA registry to support
  # both spellings: classification must understand objects using either one.
  raw[["PPTESTCD"]] = sub("^aucpext\\.(obs|pred)$", "aucpext.inf.\\1", raw[["PPTESTCD"]])
  calc[["result"]] = raw
  out = as.data.frame(nca_limits_apply(state, calc))
  expect_match(out[["exclude"]][out[["ID"]] == 1 & out[["PPTESTCD"]] == "aucinf.pred"],
               "aucpext > 20", fixed=TRUE)
  duplicate = raw[raw[["ID"]] == 1 & raw[["PPTESTCD"]] == "aucpext.inf.obs", ]
  duplicate[["PPTESTCD"]] = "aucpext.obs"
  calc[["result"]] = rbind(raw, duplicate)
  expect_error(nca_limits_apply(state, calc), "Duplicate NCA acceptance diagnostics", fixed=TRUE)
})

test_that("generated acceptance rules do not read another analysis's options", {
  old_options = PKNCA::PKNCA.options()
  on.exit(nca_limits_restore(old_options))
  state = nca_limits_run(nca_limits_options(nca_limits_state()))
  suppressWarnings(PKNCA::PKNCA.options(min.hl.r.squared=0.99,
                                        min.span.ratio=100, max.aucinf.pext=1))
  res = nca_limits_apply(state, nca_limits_result(state, "res_calc"))
  expect_true(all(is.na(as.data.frame(res)[["exclude"]])))
  expect_identical(res[["data"]][["options"]][["min.hl.r.squared"]], 0.01)
  expect_identical(res[["data"]][["options"]][["min.span.ratio"]], 0.01)
  expect_identical(res[["data"]][["options"]][["max.aucinf.pext"]], 99)
  expect_identical(PKNCA::PKNCA.options("min.hl.r.squared"), 0.99)
})

test_that("updates use native incremental or legacy full calculation", {
  old_options = PKNCA::PKNCA.options()
  on.exit(nca_limits_restore(old_options))
  incremental = !is.null(utils::getS3method("update", "PKNCAresults", optional=TRUE))
  state = nca_limits_run(nca_limits_state())
  original = PKNCA::pk.nca
  subjects = integer()
  testthat::local_mocked_bindings(
    pk.nca=function(data, ...){
      subjects <<- c(subjects, length(unique(nca_limits_conc(data)[["ID"]])))
      original(data, ...)
    }, .package="PKNCA")
  state = nca_limits_run(state, "nca_update")
  expect_length(subjects, 0)
  ana = NCA_fetch_current_ana(state)
  ds = ana[["objs"]][["ds"]][["value"]]
  ana[["manual_ds_flags"]] = data.frame(
    key=ds[["rmnt_key"]][ds[["ID"]] == 1 & ds[["TIME"]] == 24],
    flag="hlex", note="one subject")
  state = nca_limits_run(NCA_set_current_ana(state, ana), "nca_update")
  expect_equal(subjects, if(incremental) 1L else 3L)
})

test_that("generated analyses require only minimum-version PKNCA exports", {
  old_options = PKNCA::PKNCA.options()
  on.exit(nca_limits_restore(old_options))
  state = nca_builder(nca_limits_state())
  ana = NCA_fetch_current_ana(state)
  code = paste(ana[["code_components"]][["code_ana_only"]],
                ana[["code_components"]][["code_update_ana"]])
  used = unique(sub("PKNCA::", "", regmatches(code,
    gregexpr("PKNCA::[[:alnum:]_.]+", code))[[1]], fixed=TRUE))
  # Public exports checked against the 0.10.2 NAMESPACE when preparing #44.
  # In particular, do not introduce exclude_nca_by_param or require the newer
  # as.data.frame(filter_requested=) or update.PKNCAresults() APIs.
  minimum_exports = c("PKNCA.options", "PKNCAdose", "PKNCAconc", "PKNCAdata",
    "pk.nca", "get.interval.cols", "get.parameter.deps", "exclude",
    "exclude_nca_min.hl.r.squared", "exclude_nca_span.ratio")
  expect_true(all(used %in% minimum_exports),
               info=paste(setdiff(used, minimum_exports), collapse=", "))
  expect_true(all(vapply(used, function(name){
    is.function(getExportedValue("PKNCA", name))
  }, logical(1))))
})

test_that("a diagnostic requested in another interval remains gate-only here", {
  old_options = PKNCA::PKNCA.options()
  on.exit(nca_limits_restore(old_options))
  state = nca_limits_options(nca_limits_state(), pext=20)
  ana = NCA_fetch_current_ana(state)
  params = c("aucinf.obs", "cmax,aucpext.obs")
  ana[["intervals"]] = data.frame(
    start=0, stop=c(Inf, 12), np_actual=params, np_text=params, delete=FALSE)
  state = nca_limits_run(NCA_set_current_ana(state, ana))
  res = nca_limits_result(state)
  if("filter_requested" %in% names(formals(utils::getS3method("as.data.frame", "PKNCAresults")))){
    requested = as.data.frame(res, filter_requested=TRUE)
    expect_false(any(requested[["end"]] == Inf & requested[["PPTESTCD"]] == "aucpext.obs"))
    expect_true(any(requested[["end"]] == 12 & requested[["PPTESTCD"]] == "aucpext.obs"))
  }
  tabs = mk_table_nca_params(res, nps=NCA_fetch_np_meta()[["summary"]])
  expect_true(tabs[["isgood"]])
  expect_false("aucpext.obs:[0,inf]" %in% names(tabs[["one_body"]]))
  expect_true("aucpext.obs:[0,12]" %in% names(tabs[["one_body"]]))
})

test_that("saved app preloads recalculate with manual selections and numeric limits", {
  old_options = PKNCA::PKNCA.options()
  on.exit(nca_limits_restore(old_options))
  work = tempfile("nca_saved_")
  dir.create(work)
  on.exit(unlink(work, recursive=TRUE), add=TRUE)
  modules = c("ASM", "UD", "DM", "DW")
  sources = vapply(modules, function(id){
    paste0(id, ":\n  fm_yaml: config/formods.yaml\n  mod_yaml: config/", id, ".yaml\n")
  }, character(1))
  sources["UD"] = paste0(sources["UD"],
    "  data_source:\n    file_name: synthetic.csv\n    sheet: null\n    clean: false\n")
  nca = readLines(system.file(package="ruminate", "preload", "NCA_preload_minimal.yaml"))
  nca = sub('"DW"', '"UD"', nca, fixed=TRUE)
  nca = sub("^(\\s*idx:)\\s+3(.*)$", "\\1 1\\2", nca)
  nca = sub("NTIME_DY", "NTIME", sub("TIME_DY", "TIME", nca, fixed=TRUE), fixed=TRUE)
  nca = sub("include_units: yes", "include_units: no", nca, fixed=TRUE)
  preload = file.path(work, "source.yaml")
  writeLines(c(sources, nca), preload)
  app = file.path(work, "app")
  expect_true(formods::mk_preload_dir(directory=app, preload=preload,
    mod_yaml=c(system.file(package="formods", "templates", "formods.yaml"),
      vapply(modules, function(id){
        system.file(package="formods", "templates", paste0(id, ".yaml"))
      }, character(1)), system.file(package="ruminate", "templates", "NCA.yaml")))$isgood)
  utils::write.csv(nca_limits_state()[["NCA"]][["DSV"]][["ds"]][["synthetic"]][["DS"]],
                  file.path(app, "synthetic.csv"), row.names=FALSE)
  old_dir = setwd(app)
  on.exit(setwd(old_dir), add=TRUE)
  loaded = suppressWarnings(formods::FM_app_preload(session=list(), sources="preload.yaml"))
  setwd(old_dir)
  expect_true(loaded$isgood)
  state = loaded$all_sess_res$NCA$state
  ana = NCA_fetch_current_ana(state)
  ds = ana[["objs"]][["ds"]][["value"]]
  flags = data.frame(
    key=c(ds[["rmnt_key"]][ds[["ID"]] == 1 & ds[["TIME"]] %in% c(4,8,12)],
          ds[["rmnt_key"]][ds[["ID"]] == 2 & ds[["TIME"]] == 24],
          ds[["rmnt_key"]][ds[["ID"]] == 3 & ds[["TIME"]] == 0.5]),
    flag=c(rep("hlin",3), "hlex", "censor"), note="saved synthetic selection")
  ana[["manual_ds_flags"]] = flags
  ana[["nca_config"]][["min_span_ratio"]][["value"]] = 2.125
  ana[[ana[["nca_config"]][["min_span_ratio"]][["ui_id"]]]] = 2.125
  # Reviewer exclusions are saved with the analysis like point selections
  res_flags = data.frame(ID=3, PPTESTCD="aucinf.obs", reason="independent reviewer")
  ana[["manual_res_flags"]] = res_flags
  state = nca_limits_run(NCA_set_current_ana(state, ana))
  fresh = as.data.frame(nca_limits_result(state))
  expect_match(fresh[["exclude"]][fresh[["ID"]] == 3 & fresh[["PPTESTCD"]] == "aucinf.obs"],
               "independent reviewer", fixed=TRUE)
  loaded$session = formods::FM_set_mod_state(loaded$session, "NCA", state)
  asm = loaded$all_sess_res$ASM$state
  archive = file.path(work, "saved.zip")
  saved = suppressWarnings(formods::ASM_save_state(
    asm, loaded$session, archive, update_modal=FALSE))
  expect_true(saved$isgood)
  restored = suppressWarnings(formods::ASM_load_state(asm, loaded$session, archive))
  expect_true(restored$isgood)
  state = formods::FM_fetch_mod_state(restored$session, "NCA")
  ana = NCA_fetch_current_ana(state)
  expect_true(ana[["isgood"]])
  expect_equal(ana[["manual_ds_flags"]], flags)
  expect_identical(ana[["nca_config"]][["min_span_ratio"]][["value"]], 2.125)
  expect_equal(ana[["manual_res_flags"]], res_flags, ignore_attr=TRUE)
  expect_equal(as.data.frame(nca_limits_result(state)), fresh)
  state = nca_limits_run(state, "nca_update")
  expect_equal(as.data.frame(nca_limits_result(state)), fresh)
  # An old retained results object is fully recalculated by a manual update
  # and its selections are applied.
  ana = NCA_fetch_current_ana(state)
  ana[["objs"]][["res_calc"]] = NULL
  state = NCA_set_current_ana(state, ana)
  state = nca_limits_run(state, "nca_update")
  expect_equal(NCA_fetch_current_ana(state)[["manual_ds_flags"]], flags)
  expect_equal(as.data.frame(nca_limits_result(state)), fresh)
  state = nca_limits_run(state)
  expect_equal(NCA_fetch_current_ana(state)[["manual_ds_flags"]], flags)
  expect_equal(as.data.frame(nca_limits_result(state)), fresh)
})
