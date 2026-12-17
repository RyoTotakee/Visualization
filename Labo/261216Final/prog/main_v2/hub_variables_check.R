source("prog/main/main_common.R")
hub_file <- file.path(data_dir, "Hub", "GlobalTot_IAMC.gdx")
x <- rgdx(hub_file, list(name = "IAMC_Template", form = "sparse"))
vars <- x$uels[[3]]
cat(grep("^Emi_CO2($|_Ene_and_Ind|_AFO|_Oth|_Lan|_Ind_Pro|_Ene_Sup|_Car_Cap|_Ene$)", vars, value = TRUE), sep = "\n"); cat("--\n")
cat(grep("^Car_Rem", vars, value = TRUE), sep = "\n"); cat("--\n")
cat(grep("Ene_Cro|Bio_Ene|Agr_Pro|Prm_Ene_Bio", vars, value = TRUE), sep = "\n")
cat("== energy crop variables\n"); cat(grep("Ene_Cro|Agr_Pro_Ene|Lan_Cov_Cro_Ene", vars, value = TRUE), sep = "\n")
hubname <- c(MITI = "SSP2_600C_2020NDC_NoCC_LandInt_global2", MITI_PROT = "SSP2_protect_600C_2020NDC_NoCC_LandInt_global2",
             FOODPOL_PROT = "SSP2_protect_600C_2020NDC_DEMPROD_LandInt_global2", LowCDR_PROT = "SSP2_protect_600C_2020NDC_LowCDR_LandInt_global2")
v <- c("Emi_CO2", "Emi_CO2_Ene_and_Ind_Pro", "Emi_CO2_AFO", "Emi_CO2_Oth_Cap_and_Rem", "Emi_CO2_Ene_and_Ind_Pro_DAC",
       "Car_Rem", "Car_Rem_Bio_wit_CCS", "Car_Rem_Dir_Air_Cap_wit_CCS", "Car_Rem_Enh_Wea", "Car_Rem_Bio", "Car_Rem_Soi_Car_Seq",
       "Car_Rem_Frs", "Car_Rem_Lan_Use", "Car_Rem_Lan_Use_ReA", "Car_Rem_Lan_Use_ReA_Pla", "Emi_CO2_Lan_Use_Flo_Neg_Seq_Aff",
       grep("Ene_Cro", vars, value = TRUE))
d <- read_gdx_filtered(hub_file, "IAMC_Template", list(unname(hubname), "World", v, c("2050", "2100")), c("scenario", "region", "variable", "year")) %>%
  mutate(scenario = names(hubname)[match(scenario, hubname)]) %>% filter(value != 0) %>%
  pivot_wider(names_from = c(scenario, year), values_from = value) %>% select(-region)
print(as.data.frame(d), digits = 4)
