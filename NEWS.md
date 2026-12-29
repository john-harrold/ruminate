# ruminate 0.4.0 (development version)

- NCA: Specifying and excluding half-life points in the same profile and
  analysis interval now stops the analysis with a message listing the profile,
  interval and times to fix. Previously this gave a vague error or, with PKNCA
  0.12.1, the exclusions were ignored (#45).
- NCA: Figures of individual observations are generated faster for larger
  datasets (#46).
- NCA: Missing, negative or infinite collection durations now give an error with
  the name of the column. Dosing records are ignored when dosing from rows (#48).
- NCA: Column names that are not valid R names, such as "Time (h)", can now be
  used (#49).
- NCA: Points censored without a note ("Exclude" with "No notes" in the app) are
  now removed from the analysis. Previously they were shown as excluded but were
  still used in the calculations. Results for analyses with these points will
  change, including saved analyses when they are opened.
- NCA: Apply half-life r-squared, span ratio and AUC extrapolation acceptance
  limits in the app and generated code. Individual parameter tables mark
  excluded values as "Excluded"; raw results retain values and reasons.
  Gate-only extrapolation diagnostics are not added to requested tables or
  summaries. AUC limits use branch-specific numeric comparisons to avoid
  precision-dependent exclusions in PKNCA's reason-string matching. Missing
  values remain "NC", and reason text preserves configured limit precision.
  Raw calculation views/exports intentionally retain dependency and acceptance
  diagnostics for audit, including parameters not requested for summary.
  The reasons for excluded values are listed in the notes of the individual
  parameter tables (app and reports). Reported results are always rebuilt
  from the calculated results, so reasons do not accumulate across manual
  updates. Reviewer exclusions of individual results can be stored with the
  analysis (`manual_res_flags`) and are saved and reapplied with it.
  Keep generated acceptance temporaries local and treat minimum span ratio as
  numeric. Manual updates of results retained from older versions run the
  full calculation automatically.
- MB: The list of models loads much faster when nlmixr2lib has thousands of
  models, as the development version does.
- CTS: Trying to simulate a model that has no compartments now gives a message
  that explains the problem, and `mk_subjects()` returns `isgood = FALSE` with
  that message. Models with no outputs and no variability can now be simulated.
  Previously both gave a vague error.
- MB, CTS: The template apps `MB_module_components.R` and
  `CTS_module_components.R` work again. They stopped with an error when they
  were opened.
- NCA, MB, CTS: `NCA_test_mksession()`, `MB_test_mksession()` and
  `CTS_test_mksession()` now load the example into the session they are given.
  Before this the NCA template app opened without its example.
- Implemented manual point flagging to allow: censoring, exclusion of points 
  from half-life calculation, or specyfing points to use in 
  half-life calcualtion.
- Fixed typos in PKNCA parameters (`sparse_se` -> `sparse_auc_se` and `sparse_df` -> `sparse_auc_df`)
- Updated model selection in MDL to include grouping.
- Added searchable dependencies table under the App Info tab. 
- DM: Added data management (DM) module to default apps.
- NCA: Moving checksum calculation to separate functions.
- Chagned `simulate_subjects()` to use dataframes and `rbind()` instead of event tables and `etRbind()` and it's much faster now

# ruminate 0.3.2 
- Fixed bug in `simulate_rules()` that prevented proper reset of initial conditions.
- Fixed bug in `simulate_rules()` that prevented tracking of rule evaluation for individuals. 

# ruminate 0.3.1 

- CRAN release for MB module to build ODE-based models with rxode2
- CRAN release for CTS module to construct and run rule-based/adaptive trial simulations
- Fix for rxode 3.0 release.
- Using new yaml save methodology for formods, and will break previous saved states
- Added preload() and mk_preload() files
- Updated `templates/ruminate.R` and `templates/ruminate_development.R` apps
  to use the preload file in the unzipped analysis state.


# ruminate 0.2.4 

- Fixed issue where changes in data views was leading to PH appearing in the 
  NCA data source selection
- Added sparse test dataset

# ruminate 0.2.3 

- Added default naming of NCA analysis from datasets
- Added searching in selection of NCA parameters
- Fixed sparse sampling in NCA
- Added CTS (Clinical trial simulator) module (in development)

# ruminate 0.2.2 

- Fixed error in default ruminate app causing it to crash
- Separated ruminate.R sample app into two separate (the default one and one for developent.)

# ruminate 0.2.1 

- Fixed use of suggests that were not conditional. 

# ruminate 0.2.0 

- Added MB (model builder) module with (in development)
  - Support for rxode2 and NONMEM models
- Fixed bug in NCA module where column details didn't update properly when switching between analyses. 
- Fixed bug where detecting dosing from rows left the dosing records in the data frame for subsequent NCA.
- Fixed bug where the same parameter(s) were added over the same interval resulting in [[numeric]] in the reported values. Now if the same time interval is added more than once subsequent additions will update the parameters of the interval.
- Fixed stand-alone code generation and copy clipboard. 

# ruminate 0.1.1

- Initial release
