# These are the models in the CRAN release of nlmixr2lib (0.3.2). The
# development version (used for the checks on github) has thousands of models
# and more are being added. It would take hours to build all of those, so the
# tests that build models from the library are limited to these.
nlmixr2lib_cran_models = c(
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
