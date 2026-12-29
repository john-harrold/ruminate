# Testing how the NCA module handles the columns and manual flags supplied by
# the user. These use the synthetic state from helper-NCA.R: subjects 1-3 with
# observations at 0, 0.5, 1, 2, 4, 8, 12, and 24. So rec_1 to rec_8 are subject
# 1, rec_9 to rec_16 are subject 2, etc.

# Changes elements of the current analysis
nca_inputs_ana = function(state, ...){
  ana  = NCA_fetch_current_ana(state)
  opts = list(...)
  for(opt in names(opts)) ana[[opt]] = opts[[opt]]
  NCA_set_current_ana(state, ana)
}

# Applies a function to the analysis dataset and updates the code creating it
nca_inputs_ds = function(state, fun){
  ds = fun(state[["NCA"]][["DSV"]][["ds"]][["synthetic"]][["DS"]])
  state[["NCA"]][["DSV"]][["ds"]][["synthetic"]] = list(
    DS   = ds,
    code = paste0("synthetic = ", paste(deparse(ds), collapse="\n")))
  state
}

# Runs components and returns the analysis
nca_inputs_run = function(state, components="nca"){
  state = suppressMessages(suppressWarnings(
    run_nca_components(state, components=components, verbose=FALSE)))
  NCA_fetch_current_ana(state)
}

nca_inputs_flags = function(hlin, hlex){
  data.frame(key  = paste0("rec_", c(hlin, hlex)),
             flag = c(rep("hlin", length(hlin)), rep("hlex", length(hlex))),
             note = "test")
}

nca_inputs_ints = function(start, stop, params="cmax,half.life"){
  data.frame(start=start, stop=stop, np_actual=params, np_text=params, delete=FALSE)
}

conflict_msg = "cannot be both specified for and excluded from the half-life"

# ------------------------------------------------------------------
# Issue 45: points specified for and excluded from the half-life
# ------------------------------------------------------------------
test_that("half-life flag conflicts identify the profile, interval and times", {
  old_options = PKNCA::PKNCA.options()
  on.exit(nca_limits_restore(old_options))
  flags = nca_inputs_flags(hlin=c(8, 5, 7), hlex=6)
  for(component in c("nca", "nca_update")){
    ana = nca_inputs_run(nca_inputs_ana(nca_limits_state(), manual_ds_flags=flags), component)
    expect_false(ana[["isgood"]])
    expect_match(ana[["msgs"]], conflict_msg, all=FALSE, fixed=TRUE)
    expect_equal(sum(grepl("interval:", ana[["msgs"]], fixed=TRUE)), 1L)
    expect_match(ana[["msgs"]], "ID: 1, interval: [0, Inf]",  all=FALSE, fixed=TRUE)
    expect_match(ana[["msgs"]], "(hlin) at TIME: 4, 12, 24",  all=FALSE, fixed=TRUE)
    expect_match(ana[["msgs"]], "(hlex) at TIME: 8",          all=FALSE, fixed=TRUE)
    # The selections are left for the user to resolve
    expect_equal(ana[["manual_ds_flags"]], flags)
  }
})

test_that("half-life flags only conflict within a profile and interval", {
  old_options = PKNCA::PKNCA.options()
  on.exit(nca_limits_restore(old_options))
  state = nca_limits_state()

  # Different subjects
  ana = nca_inputs_run(nca_inputs_ana(state,
    manual_ds_flags = nca_inputs_flags(hlin=5:7, hlex=16)))
  expect_true(ana[["isgood"]])

  # Same subject in separate intervals
  flags = nca_inputs_flags(hlin=3:5, hlex=7)
  ana = nca_inputs_run(nca_inputs_ana(state, manual_ds_flags=flags,
    intervals = nca_inputs_ints(start=c(0, 8), stop=c(4, 24))))
  expect_true(ana[["isgood"]])

  # Points on the boundary belong to both intervals. Here 8 is specified for the
  # first and is then also in the second with the exclusion at 12.
  flags = nca_inputs_flags(hlin=4:6, hlex=7)
  ana = nca_inputs_run(nca_inputs_ana(state, manual_ds_flags=flags,
    intervals = nca_inputs_ints(start=c(0, 8), stop=c(8, 24))))
  expect_false(ana[["isgood"]])
  expect_match(ana[["msgs"]], "interval: [8, 24]", all=FALSE, fixed=TRUE)
  expect_no_match(ana[["msgs"]], "interval: [0, 8]", fixed=TRUE)

  # Flags for records that are not in the dataset are not a conflict
  current_ana = NCA_fetch_current_ana(nca_inputs_ana(state,
    manual_ds_flags = nca_inputs_flags(hlin=5, hlex=999)))
  expect_null(NCA_check_hl_flags(current_ana, NCA_fetch_ana_ds(state, current_ana)))

  # Same subject and times but different groups
  grouped = nca_inputs_ds(state, function(ds) rbind(cbind(ds, GRP="A"), cbind(ds, GRP="B")))
  ana = nca_inputs_run(nca_inputs_ana(grouped, col_group="GRP",
    manual_ds_flags = nca_inputs_flags(hlin=5:7, hlex=24 + 6)))
  expect_true(ana[["isgood"]])
})

test_that("half-life flags are compared across subjects for sparse sampling", {
  old_options = PKNCA::PKNCA.options()
  on.exit(nca_limits_restore(old_options))
  # Each subject is only sampled a couple of times
  state = nca_inputs_ds(nca_limits_state(), function(ds){
    ds[["ID"]] = rep(1:12, length.out=nrow(ds))
    ds})
  state = nca_inputs_ana(state, sampling="sparse",
    intervals = nca_inputs_ints(start=c(0, 0), stop=c(24, 1), params="sparse_auclast"))
  ana = nca_inputs_run(nca_inputs_ana(state,
    manual_ds_flags = nca_inputs_flags(hlin=5, hlex=6)))
  expect_false(ana[["isgood"]])
  # Only the interval containing the points is listed
  expect_equal(sum(grepl("interval:", ana[["msgs"]], fixed=TRUE)), 1L)
  expect_match(ana[["msgs"]], "interval: [0, 24]", all=FALSE, fixed=TRUE)
})

# ------------------------------------------------------------------
# Censoring points with and without a note
# ------------------------------------------------------------------
test_that("flag_nca_ds censors records when there is no note", {
  DS       = nca_limits_state()[["NCA"]][["DSV"]][["ds"]][["synthetic"]][["DS"]]
  flag     = function(ds_flags) flag_nca_ds(DS, col_map=list(col_conc="DV"), ds_flags=ds_flags,
    flag_map = lapply(c(obs="obs", blq="blq", ns="ns", censor="censor", hlex="hlex", hlin="hlin"),
                      function(x) list(description=x)))
  keys = data.frame(key  = c("rec_4",  "rec_5", "rec_6"),
                    flag = c("censor", "hlex",  "hlin"))
  # PKNCA uses records where the exclusion is either missing or empty
  is_used = function(ds) ds[["rmnt_cens"]] %in% c(NA, "")

  for(note in list("", " ", "\n", NA, "bad sample")){
    ds = flag(cbind(keys, note=note))
    # Only the censored record is removed
    expect_equal(ds[["rmnt_key"]][!is_used(ds)], "rec_4")
    # The notes shown to the user are not changed
    expect_equal(ds[["rmnt_note"]][4:6], rep(as.character(note), 3))
  }
  # A note is used as the reason when there is one
  expect_equal(ds[["rmnt_cens"]][4], "bad sample")
  # The note column is optional
  expect_equal(which(!is_used(flag(keys))), 4)
  # The app uses an empty tibble when nothing has been flagged
  expect_true(all(is_used(flag(dplyr::tibble()))))
})

test_that("points censored in the app without a note are not used in the analysis", {
  old_options = PKNCA::PKNCA.options()
  on.exit(nca_limits_restore(old_options))
  # These keep the state so updates start from the results without any flags,
  # the same way they do when points are selected in the app
  run = function(state, component){
    state = suppressMessages(suppressWarnings(
      run_nca_components(state, components=component, verbose=FALSE)))
    ana = NCA_fetch_current_ana(state)
    expect_true(ana[["isgood"]], info=paste(ana[["msgs"]], collapse="\n"))
    state
  }
  # Updates put the recalculated subjects at the end so the results are sorted
  result = function(state){
    res = as.data.frame(NCA_fetch_current_ana(state)[["objs"]][["res"]][["value"]])
    dplyr::arrange(res, ID, start, end, PPTESTCD)
  }
  cmax   = function(state){
    res = result(state)
    res[["PPORRES"]][res[["ID"]] == 1 & res[["PPTESTCD"]] == "cmax"]
  }

  # For subject 1 the highest concentration is 12 (rec_4) and the next is 10
  state = run(nca_limits_state(), "nca")
  expect_equal(cmax(state), 12)
  # Censoring should be the same as removing the record from the dataset
  removed = run(nca_inputs_ds(state, function(ds) ds[-4, ]), "nca")
  expect_equal(cmax(removed), 10)

  # Selecting "No notes" in the app stores an empty note
  no_note = nca_inputs_ana(state, manual_ds_flags=data.frame(key="rec_4", flag="censor", note=""))
  for(component in c("nca", "nca_update")){
    censored = run(no_note, component)
    expect_equal(result(censored), result(removed))
  }

  # Removing the flag puts the point back in the analysis
  cleared = run(nca_inputs_ana(censored, manual_ds_flags=data.frame()), "nca_update")
  expect_equal(result(cleared), result(state))
})

# ------------------------------------------------------------------
# Issue 46: assigning observations to intervals in figures
# ------------------------------------------------------------------
test_that("figures assign observations to the first matching interval", {
  old_options = PKNCA::PKNCA.options()
  on.exit(nca_limits_restore(old_options))
  ana = nca_inputs_run(nca_inputs_ana(nca_limits_state(),
    intervals = nca_inputs_ints(start=c(0, 4), stop=c(4, 12))))
  expect_true(ana[["isgood"]])
  value  = function(obj) ana[["objs"]][[obj]][["value"]]
  figs   = suppressWarnings(mk_figure_ind_obs(
    nca_res = value("res"), col_map = value("col_map"), flag_map = value("flag_map"),
    nps     = NCA_fetch_np_meta()[["summary"]], nfrows = 1, nfcols = 2))
  expect_true(figs[["isgood"]])
  expect_named(figs[["figures"]], c("Figure_1", "Figure_2"))
  plot_ds = figs[["figures"]][["Figure_1"]][["gg"]][["data"]]
  plot_ds = plot_ds[plot_ds[["ID"]] == 1, ]
  # 4 is in both intervals and 24 is not in either of them
  expect_equal(plot_ds[["TIME"]], c(0, 0.5, 1, 2, 4, 8, 12, 24))
  expect_equal(plot_ds[["rmnt_int_str"]],
               c(rep("int_0_4", 5), rep("int_4_12", 2), NA))
})

# ------------------------------------------------------------------
# Issue 48: missing collection durations
# ------------------------------------------------------------------
test_that("bad collection durations identify the column", {
  old_options = PKNCA::PKNCA.options()
  on.exit(nca_limits_restore(old_options))
  for(value in c(0, NA, -1, Inf)){
    state = nca_inputs_ds(nca_limits_state(), function(ds){
      ds[["DUR"]]    = 0
      ds[["DUR"]][3] = value
      ds})
    ana = nca_inputs_run(nca_inputs_ana(state, col_dur="DUR"))
    expect_equal(ana[["isgood"]], identical(value, 0))
    if(!ana[["isgood"]]){
      expect_match(ana[["msgs"]], if(is.na(value)) "Column: DUR should not have NA values." else
        "Column: DUR should not have negative or infinite values.", all=FALSE, fixed=TRUE)
    }
  }
})

test_that("collection durations are not needed for dosing records", {
  old_options = PKNCA::PKNCA.options()
  on.exit(nca_limits_restore(old_options))
  state = nca_inputs_ds(nca_limits_state(), function(ds){
    dose = ds[ds[["TIME"]] == 0, ]
    dose[["DV"]] = NA
    rbind(cbind(dose, EVID=1, DUR=NA), cbind(ds, EVID=0, DUR=0))})
  state = nca_inputs_ana(state, col_dur="DUR", col_evid="EVID", dose_from="rows")
  expect_true(nca_inputs_run(state)[["isgood"]])
  # They are still needed for the observations
  state = nca_inputs_ds(state, function(ds){
    ds[["DUR"]][nrow(ds)] = NA
    ds})
  ana = nca_inputs_run(state)
  expect_false(ana[["isgood"]])
  expect_match(ana[["msgs"]], "Column: DUR should not have NA values.", all=FALSE, fixed=TRUE)
})

# ------------------------------------------------------------------
# Issue 49: column names that are not valid R symbols
# ------------------------------------------------------------------
test_that("column names that are not valid R symbols give the same results", {
  old_options = PKNCA::PKNCA.options()
  on.exit(nca_limits_restore(old_options))
  components = c("nca", "fg_ind_obs", "tb_ind_obs", "tb_ind_obs_flags", "tb_ind_params")
  new_names  = c(ID    = "Subject ID",  TIME = "Time (h)",   NTIME    = "Nominal Time (h)",
                 DV    = "Conc (ng/mL)", DOSE = "Dose (mg)",  ROUTE    = "Dose Route",
                 GRP   = "Dose Group",  CMT  = "Analyte Name", DOSE_NUM = "Dose Number",
                 EVID  = "Event ID",    DUR  = "Duration (h)")
  mapping = list(col_id="ID", col_time="TIME", col_ntime="NTIME", col_conc="DV",
    col_dose="DOSE", col_route="ROUTE", col_group="GRP", col_analyte="CMT",
    col_cycle="DOSE_NUM", col_dur="DUR")

  for(dose_from in c("cols", "rows")){
    simple = nca_inputs_ds(nca_limits_state(), function(ds){
      # The patterns in the route map should be applied as well
      ds = cbind(ds, GRP="A", CMT="C_ng_ml", DUR=0)
      ds[["ROUTE"]] = "sc"
      if(dose_from == "rows"){
        dose = ds[ds[["TIME"]] == 0, ]
        ds   = rbind(cbind(dose, EVID=1), cbind(ds, EVID=0))
      }
      ds})
    if(dose_from == "rows") mapping[["col_evid"]] = "EVID"
    # The report object is used when building tables
    simple[["NCA"]][["docx_rpt"]] = onbrand::read_template(
      template = file.path(system.file(package="onbrand"), "templates", "report.docx"),
      mapping  = file.path(system.file(package="onbrand"), "templates", "report.yaml"))
    simple = do.call(nca_inputs_ana, c(list(simple, dose_from=dose_from,
      manual_ds_flags=nca_inputs_flags(hlin=NULL, hlex=8)), mapping))
    renamed = nca_inputs_ds(simple, function(ds){
      names(ds) = new_names[names(ds)]
      ds})
    renamed = do.call(nca_inputs_ana, c(list(renamed), lapply(mapping, function(x) new_names[[x]])))

    ana_simple  = nca_inputs_run(simple,  components)
    ana_renamed = nca_inputs_run(renamed, components)
    expect_true(ana_simple[["isgood"]],  info=paste(ana_simple[["msgs"]],  collapse="\n"))
    expect_true(ana_renamed[["isgood"]], info=paste(ana_renamed[["msgs"]], collapse="\n"))

    # Names that are valid symbols do not change the generated code
    expect_no_match(ana_simple[["code_components"]][["code_ana_only"]], "`TIME`", fixed=TRUE)

    # The results only differ by the column names
    result = function(ana) as.data.frame(ana[["objs"]][["res"]][["value"]])
    expect_gt(nrow(result(ana_simple)), 0)
    expect_equal(unname(as.list(result(ana_renamed))), unname(as.list(result(ana_simple))))
    for(table in c("tb_ind_obs", "tb_ind_obs_flags", "tb_ind_params")){
      body = function(ana) unname(as.matrix(ana[["objs"]][[table]][["value"]][["one_body"]]))
      expect_gt(nrow(body(ana_simple)), 0)
      expect_equal(body(ana_renamed), body(ana_simple))
    }
    for(ana in list(ana_simple, ana_renamed)){
      expect_no_error(suppressWarnings(ggplot2::ggplot_build(
        ana[["objs"]][["fg_ind_obs"]][["value"]][["figures"]][["Figure_1"]][["gg"]])))
    }

    # Updating with manual flags and the stand-alone script
    expect_true(nca_inputs_run(renamed, "nca_update")[["isgood"]])
    env = new.env(parent=globalenv())
    suppressMessages(suppressWarnings(eval(parse(text=ana_renamed[["code_sa"]]), envir=env)))
    expect_equal(as.data.frame(env[[ana_renamed[["objs"]][["res"]][["name"]]]]), result(ana_renamed))
  }
})
