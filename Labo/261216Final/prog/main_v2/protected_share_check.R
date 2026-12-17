source("prog/main/main_common.R")
suppressPackageStartupMessages({library(terra)})
grid_years <- c(2005L, 2010L, seq(2020L, 2100L, by = 10L))
nc_file <- function(key) file.path(data_dir, "PLUM", "nc", paste0("AIM-LUmap_", scenario_names[[key]], ".nc"))
# 1. IAMC
p <- read_plum(c("BAU","PROT","MITI","MITI_PROT"), "WLD",
  c("Lan_Cov","Lan_Cov_Pro_Are_Prm_Sec_Frs_Gra","Lan_Cov_Frs","Lan_Cov_Frs_Aff_and_Ref","Lan_Cov_Oth_Nat_Lan","Lan_Cov_Pst"), c(2030,2100)) %>%
  pivot_wider(names_from = variable, values_from = value) %>%
  mutate(nat = Lan_Cov_Frs - Lan_Cov_Frs_Aff_and_Ref + Lan_Cov_Oth_Nat_Lan,
         share_land = 100*Lan_Cov_Pro_Are_Prm_Sec_Frs_Gra/Lan_Cov, share_nat = 100*Lan_Cov_Pro_Are_Prm_Sec_Frs_Gra/nat)
print(as.data.frame(p %>% select(scenario, year, Lan_Cov, prot = Lan_Cov_Pro_Are_Prm_Sec_Frs_Gra, nat, share_land, share_nat)), digits = 4)
# 2. target maps
input_dir <- file.path(data_dir, "InputData")
rg <- function(gdx, s, v){x<-rgdx.param(gdx,s);names(x)[1:2]<-c("G",v);x%>%transmute(G=as.integer(as.character(G)),!!v:=as.numeric(.data[[v]]))}
pl <- rgdx.param(file.path(input_dir,"LC_cons_AIM_omit0_v3.gdx"),"LC_cons_AIM_v3"); names(pl)<-c("I","J","source","lc","value")
print(unique(as.character(pl$source))); print(unique(as.character(pl$lc)))
plx <- pl %>% filter(as.character(source)=="WildArea_KBA_WDPA", as.character(lc) %in% c("FRS","ONV")) %>%
  group_by(I=as.integer(as.character(I)),J=as.integer(as.character(J))) %>% summarise(protect_layer=sum(as.numeric(value)),.groups="drop")
pli <- pl %>% filter(as.character(source)=="WildArea_KBA_WDPA") %>%
  group_by(I=as.integer(as.character(I)),J=as.integer(as.character(J))) %>% summarise(layer_all=sum(as.numeric(value)),.groups="drop")
g <- rgdx.set(file.path(input_dir,"data_prep.gdx"),"MAP_GIJ") %>% transmute(G=as.integer(as.character(G)),I=as.integer(as.character(I)),J=as.integer(as.character(J))) %>%
  left_join(rg(file.path(input_dir,"policydata.gdx"),"protect_bs","protect_bs"),by="G") %>% left_join(plx,by=c("I","J")) %>% left_join(pli,by=c("I","J")) %>%
  left_join(rgdx.param(file.path(input_dir,"ssppopmap.gdx"),"popdens") %>% filter(as.character(Y)=="2030",as.character(SSP)=="SSP2") %>%
    transmute(G=as.integer(as.character(G)),popdens=as.numeric(popdens)),by="G") %>%
  mutate(across(c(protect_bs,protect_layer,layer_all,popdens),~coalesce(.x,0)),
         lowpop = popdens < .1,
         target_bau=if_else(lowpop,1,pmin(1,protect_bs)), target_protect=if_else(lowpop,1,pmin(1,pmax(protect_bs,protect_layer))))
area <- rast(nc_file("MITI"), subds="pixel_area"); ref <- rast(nc_file("MITI"), subds="LC_area_share")
lf <- app(ref[[grep(paste0("_", match(2030, grid_years), "$"), names(ref), value=TRUE)]], sum, na.rm=TRUE)
cells <- cellFromRowCol(area, g$I, g$J)
g$area <- values(area)[cells]; g$landfrac <- values(lf)[cells]; g$land <- g$area*pmin(1,coalesce(g$landfrac,0))
cat("land units:", sum(g$land), " (pixel_area unit?) \n")
w <- function(x) 100*sum(x*g$land,na.rm=TRUE)/sum(g$land,na.rm=TRUE)
cat(sprintf("target_bau %.1f  target_protect %.1f\n", w(g$target_bau), w(g$target_protect)))
cat(sprintf("protect_bs only %.1f  WildArea_KBA_WDPA FRS+ONV only %.1f  all lc %.1f\n", w(pmin(1,g$protect_bs)), w(pmin(1,g$protect_layer)), w(pmin(1,g$layer_all))))
cat(sprintf("share of land with popdens<0.1: %.1f\n", w(as.numeric(g$lowpop))))
cat(sprintf("max(bs,layer) without popdens rule: %.1f\n", w(pmin(1,pmax(g$protect_bs,g$protect_layer)))))
g$lat <- yFromCell(area, cells)
h <- g %>% filter(lat > -60)
w2 <- function(x) 100*sum(x*h$land,na.rm=TRUE)/sum(h$land,na.rm=TRUE)
cat("land excl. Antarctica:", sum(h$land), "\n")
cat(sprintf("excl. Antarctica: target_bau %.1f target_protect %.1f layer FRS+ONV %.1f popdens<0.1 %.1f\n",
  w2(h$target_bau), w2(h$target_protect), w2(pmin(1,h$protect_layer)), w2(as.numeric(h$lowpop))))
