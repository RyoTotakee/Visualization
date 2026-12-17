# Common settings for the Supplementary figures (prog/supplementary/figure_s*.R). The data readers, regions and
# themes are those of the main figures (prog/main/main_common.R); figures are written to
# output/publication_figures_<DATA_VERSION>/supplementary/.
source(file.path(dirname(dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))))),
                 "main", "main_common.R"))
theme_set(theme_classic(base_size = 13.5))
supp_output_dir <- file.path(project_dir, "output", paste0("publication_figures_", data_version), "supplementary")
supp_data_dir <- file.path(supp_output_dir, "data")
dir.create(supp_data_dir, showWarnings = FALSE, recursive = TRUE)
save_supp_figure <- function(plot, name, width, height, dpi = 300) {
  ggsave(file.path(supp_output_dir, paste0(name, ".png")), plot, width = width, height = height, units = "in",
         dpi = dpi, bg = "white", limitsize = FALSE)
  ggsave(file.path(supp_output_dir, paste0(name, ".pdf")), plot, width = width, height = height, units = "in",
         device = cairo_pdf, bg = "white", limitsize = FALSE)
}

# The seven scenarios of Figure 6 and their protected-area variants with the Wu et al. protection map.
scenario_names <- c(scenario_names,
  FOODPOL_PROT = "SSP2_FOODPOL_protect_600C_2020NDC_NoCC_LandInt_global2",
  LowCDR_PROT = "SSP2LowCDR_protect_600C_2020NDC_NoCC_LandInt_global2",
  LowCDR_FOODPOL_PROT = "SSP2LowCDR_FOODPOL_protect_600C_2020NDC_NoCC_LandInt_global2",
  PROTWu = "SSP2_protectWu_BaU_NoCC_LandInt_global2",
  MITI_PROTWu = "SSP2_protectWu_600C_2020NDC_NoCC_LandInt_global2",
  FOODPOL_PROTWu = "SSP2_FOODPOL_protectWu_600C_2020NDC_NoCC_LandInt_global2",
  LowCDR_PROTWu = "SSP2LowCDR_protectWu_600C_2020NDC_NoCC_LandInt_global2",
  LowCDR_FOODPOL_PROTWu = "SSP2LowCDR_FOODPOL_protectWu_600C_2020NDC_NoCC_LandInt_global2")
# AIM-Hub runs of the same scenarios (AIM-Hub names the food policies DEMPROD).
hub_names <- c(BAU = "SSP2_BaU_NoCC", PROT = "SSP2_protect_BaU_NoCC", MITI = "SSP2_600C_2020NDC_NoCC",
               MITI_PROT = "SSP2_protect_600C_2020NDC_NoCC", FOODPOL_PROT = "SSP2_protect_600C_2020NDC_DEMPROD",
               LowCDR_PROT = "SSP2_protect_600C_2020NDC_LowCDR",
               LowCDR_FOODPOL_PROT = "SSP2_protect_600C_2020NDC_LowCDRDEMPROD",
               PROTWu = "SSP2_protectWu_BaU_NoCC", MITI_PROTWu = "SSP2_protectWu_600C_2020NDC_NoCC",
               FOODPOL_PROTWu = "SSP2_protectWu_600C_2020NDC_DEMPROD", LowCDR_PROTWu = "SSP2_protectWu_600C_2020NDC_LowCDR",
               LowCDR_FOODPOL_PROTWu = "SSP2_protectWu_600C_2020NDC_LowCDRDEMPROD")
hub_names <- setNames(paste0(hub_names, "_LandInt_global2"), names(hub_names))
hub_file <- file.path(data_dir, "Hub", "GlobalTot_IAMC.gdx")
main_keys <- c("BAU", "PROT", "MITI", "MITI_PROT", "FOODPOL_PROT", "LowCDR_PROT", "LowCDR_FOODPOL_PROT")
scenario_labels <- c(BAU = "BAU", PROT = "PROT", MITI = "MITI", MITI_PROT = "MITI_PROT", FOODPOL_PROT = "+ food policies",
                     LowCDR_PROT = "+ low land CDR", LowCDR_FOODPOL_PROT = "+ low land CDR\n+ food policies")
scenario_groups <- c(BAU = "No mitigation", PROT = "No mitigation", MITI = "Mitigation", MITI_PROT = "Mitigation",
                     FOODPOL_PROT = "Food policies", LowCDR_PROT = "Low land CDR", LowCDR_FOODPOL_PROT = "Combined")
group_colours <- c(`No mitigation` = "#8C8C8C", Mitigation = "#4E79A7", `Food policies` = "#59A14F",
                   `Low land CDR` = "#F28E2B", Combined = "#6A3D9A")
# Scenarios, labels and colours of the time-series panels: BAU, MITI_PROT and MITI_PROT with food policies, low land
# CDR and both (colours as in Figure 6).
line_keys <- c("BAU", "MITI_PROT", "FOODPOL_PROT", "LowCDR_PROT", "LowCDR_FOODPOL_PROT")
line_labels <- c(BAU = "BAU", MITI_PROT = "MITI_PROT", FOODPOL_PROT = "MITI_PROT + food policies",
                 LowCDR_PROT = "MITI_PROT + low land CDR", LowCDR_FOODPOL_PROT = "MITI_PROT + low land CDR\n+ food policies")
line_colours <- setNames(c("#2B2B2B", "#4E79A7", "#59A14F", "#F28E2B", "#6A3D9A"), unname(line_labels))