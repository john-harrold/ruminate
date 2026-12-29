# Testing the template apps in inst/templates. These apps aren't run when the
# package is checked, so changes to the module functions they use can break them
# without being noticed.
suppressMessages(suppressWarnings(library(formods)))
suppressMessages(suppressWarnings(library(ruminate)))

test_that("Template apps only use arguments the module functions have", {
  # Returns a list with all of the function calls in an expression
  find_calls = function(x){
    res = list()
    if(is.call(x)){
      res = list(x)
    }
    if(is.recursive(x)){
      for(element in as.list(x)){
        # Skipping empty arguments like the one in x[1, ]
        if(!missing(element) && !is.null(element)){
          res = c(res, find_calls(element))
        }
      }
    }
  res}

  template_files = list.files(system.file(package="ruminate", "templates"),
                              pattern    = "\\.R$",
                              full.names = TRUE)
  ncalls = 0
  for(template_file in template_files){
    for(tmp_call in find_calls(parse(template_file))){
      # Removing the package from calls like formods::ASM_Server()
      fcn_name = sub("^.*::", "", deparse(tmp_call[[1]])[1])

      # These start the modules and load their example data
      if(grepl("(_Server|_test_mksession)$", fcn_name)){
        ncalls = ncalls + 1
        # match.call() gives an error if the call has an argument that the
        # function doesn't
        call_error = tryCatch({
            match.call(get(fcn_name), tmp_call)
            NULL
          },
          error = function(e){ conditionMessage(e) })
        expect_null(call_error,
          info = paste0(basename(template_file), " ", fcn_name, "(): ", call_error))
      }
    }
  }

  # This makes sure the calls above were actually found
  expect_gt(ncalls, 0)
})

# Returns the server function from a template app. testServer() can use this
# to run the app without a browser.
fetch_template_server = function(template_file){
  app_env = new.env()
  suppressMessages(suppressWarnings(
    source(system.file(package="ruminate", "templates", template_file), local=app_env)))
app_env[["server"]]}

# These packages are used in the ui of the apps
ui_pkgs_found = is_installed("shinydashboard") & is_installed("prompter")

# readxl is needed for the data in the NCA example
if(ui_pkgs_found & is_installed("readxl")){
  test_that("NCA template app starts with the example loaded", {
    suppressMessages(suppressWarnings(
      shiny::testServer(fetch_template_server("NCA_module_components.R"), {
        ana_ui = as.character(session$getOutput("NCA-ui_nca_curr_anas")[["html"]])
        expect_match(ana_ui, "PK Example", fixed=TRUE)
      })
    ))
  })
}

# The MB and CTS modules need the rxode2 family of packages
if(ui_pkgs_found & Sys.getenv("ruminate_rxfamily_found") == "TRUE"){
  test_that("MB template app starts and lists the models", {
    suppressMessages(suppressWarnings(
      shiny::testServer(fetch_template_server("MB_module_components.R"), {
        session$setInputs("MB-base_from" = "catalog")
        catalog_ui = as.character(session$getOutput("MB-ui_select_model_catalog")[["html"]])
        expect_match(catalog_ui, "PK_1cmt_des", fixed=TRUE)
      })
    ))
  })

  test_that("CTS template app starts with the example loaded", {
    suppressMessages(suppressWarnings(
      shiny::testServer(fetch_template_server("CTS_module_components.R"), {
        # The compartments for dosing come from the model in the example
        session$setInputs("CTS-rule_type" = "dose")
        dosing_ui = as.character(session$getOutput("CTS-CTS_ui_action_dosing_state")[["html"]])
        expect_match(dosing_ui, "central", fixed=TRUE)
      })
    ))
  })
}
