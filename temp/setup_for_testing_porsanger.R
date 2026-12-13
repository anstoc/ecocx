#Loads test model, then runs baseline, climate-only, and socioeconomic scenarios

#library(ecocx)

model_file='C:\\Users\\ANC\\OneDrive - NIVA\\Projects\\2024ActNow\\FINAL\\Model\\porsanger_base.eiixml'


ewe_link=connect_to_ewe("C:\\Users\\ANC\\OneDrive - NIVA\\Projects\\2025\\2025CLIMAX\\WP1\\TestRunConsole\\EwERunConsole-1.0.61\\EwERunConsole.exe")

#load model
m=load_model_from_xml(model_file)

for(n in names(m$ecosim$forcing_functions))
{
  if(length(m$ecosim$forcing_functions[[n]]$values)==1) {m$ecosim$forcing_functions[[n]]$values=rep(m$ecosim$forcing_functions[[n]]$values,length(m$ecosim$fishing_effort[[1]]$values))}
}

factor_set=new_ecosim_factor_set(m)

#create dummy design
design=sampler_random(factor_set,size=8)
design$run_name=c("Base","RCP26","RCP45","RCP85","Sustainability","RegRivalry","Inequality","WorldMarkets")

##### TEMPERATURE

setwd("C:\\Users\\ANC\\OneDrive - NIVA\\Projects\\2024ActNow\\FINAL\\Inputs\\Temperature")

#temp_bottom
v=rep(read.csv("ts_temp_bottom_ssp126.csv")[,2],each=12)
factor_set=add_level_ecosim_forcing(factor_set,"temp_bottom","ssp126",v,0)
v=rep(read.csv("ts_temp_bottom_ssp245.csv")[,2],each=12)[25:2424]
factor_set=add_level_ecosim_forcing(factor_set,"temp_bottom","ssp245",v,0)
v=rep(read.csv("ts_temp_bottom_ssp585.csv")[,2],each=12)[25:2424]
factor_set=add_level_ecosim_forcing(factor_set,"temp_bottom","ssp585",v,0)
plot_ecosim_factor_levels(factor_set,"temp_bottom")

design$temp_bottom=c("default","ssp126","ssp245","ssp585","ssp126","ssp585","ssp245","ssp585")

#temp_25m
v=rep(read.csv("ts_temp_25m_ssp126.csv")[,2],each=12)[25:2424]
factor_set=add_level_ecosim_forcing(factor_set,"temp_25m","ssp126",v,0)
v=rep(read.csv("ts_temp_25m_ssp245.csv")[,2],each=12)[25:2424]
factor_set=add_level_ecosim_forcing(factor_set,"temp_25m","ssp245",v,0)
v=rep(read.csv("ts_temp_25m_ssp585.csv")[,2],each=12)[25:2424]
factor_set=add_level_ecosim_forcing(factor_set,"temp_25m","ssp585",v,0)
plot_ecosim_factor_levels(factor_set,"temp_25m")

design$temp_25m=c("default","ssp126","ssp245","ssp585","ssp126","ssp585","ssp245","ssp585")


#temp_5m
v=rep(read.csv("ts_temp_5m_ssp126.csv")[,2],each=12)[25:2424]
factor_set=add_level_ecosim_forcing(factor_set,"temp_5m","ssp126",v,0)
v=rep(read.csv("ts_temp_5m_ssp245.csv")[,2],each=12)[25:2424]
factor_set=add_level_ecosim_forcing(factor_set,"temp_5m","ssp245",v,0)
v=rep(read.csv("ts_temp_5m_ssp585.csv")[,2],each=12)[25:2424]
factor_set=add_level_ecosim_forcing(factor_set,"temp_5m","ssp585",v,0)
plot_ecosim_factor_levels(factor_set,"temp_5m")

design$temp_5m=c("default","ssp126","ssp245","ssp585","ssp126","ssp585","ssp245","ssp585")

#temp_02to10_5m
v=rep(read.csv("ts_02to10temp_5m_ssp126.csv")[,2],each=12)[25:2424]
factor_set=add_level_ecosim_forcing(factor_set,"temp_02to10_5m","ssp126",v,0)
v=rep(read.csv("ts_02to10temp_5m_ssp245.csv")[,2],each=12)[25:2424]
factor_set=add_level_ecosim_forcing(factor_set,"temp_02to10_5m","ssp245",v,0)
v=rep(read.csv("ts_02to10temp_5m_ssp585.csv")[,2],each=12)[25:2424]
factor_set=add_level_ecosim_forcing(factor_set,"temp_02to10_5m","ssp585",v,0)
plot_ecosim_factor_levels(factor_set,"temp_02to10_5m")

design$temp_02to10_5m=c("default","ssp126","ssp245","ssp585","ssp126","ssp585","ssp245","ssp585")

#ph_25m
setwd("C:\\Users\\ANC\\OneDrive - NIVA\\Projects\\2024ActNow\\FINAL\\Inputs\\PH")

v=rep(read.csv("ts_ph_25m_ssp126.csv")[,2],each=12)
factor_set=add_level_ecosim_forcing(factor_set,"ph_25m","ssp126",v,0)
v=rep(read.csv("ts_ph_25m_ssp245.csv")[,2],each=12)[25:2424]
factor_set=add_level_ecosim_forcing(factor_set,"ph_25m","ssp245",v,0)
v=rep(read.csv("ts_ph_25m_ssp585.csv")[,2],each=12)[25:2424]
factor_set=add_level_ecosim_forcing(factor_set,"ph_25m","ssp585",v,0)
plot_ecosim_factor_levels(factor_set,"ph_25m")

design$ph_25m=c("default","ssp126","ssp245","ssp585","ssp126","ssp585","ssp245","ssp585")

##### FLEETS
setwd("C:\\Users\\ANC\\OneDrive - NIVA\\Projects\\2024ActNow\\FINAL\\Inputs\\Fleets")

#King crab
v=read.csv("king_crab_p20.csv")[,3]
factor_set=add_level_ecosim_effort(factor_set,"Kingcrab","plus20",v,0)
v=read.csv("king_crab_p30.csv")[,3]
factor_set=add_level_ecosim_effort(factor_set,"Kingcrab","plus30",v,0)
plot_ecosim_factor_levels(factor_set,"Kingcrab")

design$Kingcrab=c("default","default","default","default","plus30","plus30","plus30","plus20")

#Seals
v=read.csv("sealing_p30.csv")[,3]
factor_set=add_level_ecosim_effort(factor_set,"Seals","plus30",v,0)
v=read.csv("sealing_p100.csv")[,3]
factor_set=add_level_ecosim_effort(factor_set,"Seals","plus100",v,0)
plot_ecosim_factor_levels(factor_set,"Seals")

design$Seals=c("default","default","default","default","plus30","plus30","plus30","plus100")

#Cod
v=read.csv("cod_m30.csv")[,3]
factor_set=add_level_ecosim_effort(factor_set,"Cod","minus30",v,0)
v=read.csv("cod_p10.csv")[,3]
factor_set=add_level_ecosim_effort(factor_set,"Cod","plus10",v,0)
v=read.csv("cod_p30.csv")[,3]
factor_set=add_level_ecosim_effort(factor_set,"Cod","plus30",v,0)
plot_ecosim_factor_levels(factor_set,"Cod")

design$Cod=c("default","default","default","default","minus30","plus30","minus30","plus10")

#Cod_ldiscs
v=read.csv("cod_discard_reduction.csv")[,3]
factor_set=add_level_ecosim_effort(factor_set,"cod_ldiscs","reduced",v,0)
plot_ecosim_factor_levels(factor_set,"cod_ldiscs")

design$cod_ldiscs=c("default","default","default","default","reduced","default","reduced","reduced")

#Salmonid effort is set to same levels as cod
v=read.csv("cod_m30.csv")[,3]
factor_set=add_level_ecosim_effort(factor_set,"Salmonid","minus30",v,0)
v=read.csv("cod_p10.csv")[,3]
factor_set=add_level_ecosim_effort(factor_set,"Salmonid","plus10",v,0)
v=read.csv("cod_p30.csv")[,3]
factor_set=add_level_ecosim_effort(factor_set,"Salmonid","plus30",v,0)
plot_ecosim_factor_levels(factor_set,"Salmonid")

design$Salmonid=c("default","default","default","default","minus30","plus30","minus30","plus10")

#Otter
v=read.csv("otter_hunting.csv")[,3]
factor_set=add_level_ecosim_effort(factor_set,"Otter","hunting",v,0)
plot_ecosim_factor_levels(factor_set,"Otter")

design$Otter=c("default","default","default","default","default","hunting","default","default")

#Aqua_lice
v=read.csv("aqua_lice.csv")[,3]
factor_set=add_level_ecosim_effort(factor_set,"Aqua_lice","full",v,0)
v=read.csv("aqua_lice.csv")[,4]
factor_set=add_level_ecosim_effort(factor_set,"Aqua_lice","half",v,0)
plot_ecosim_factor_levels(factor_set,"Aqua_lice")

design$Aqua_lice=c("default","default","default","default","default","full","half","full")

#Urchin_cull
v=read.csv("urchin_removal.csv")[,3]
factor_set=add_level_ecosim_effort(factor_set,"Urchin_cull","yes",v,0)
plot_ecosim_factor_levels(factor_set,"Urchin_cull")

design$Urchin_cull=c("default","default","default","default","yes","default","default","yes")


#run all
library(future.apply)
plan(multisession)

out_folder="C:\\ecocx_outputs\\ACTNOW\\test_runs"
cx_table=run_ecosim_experiment(design,model_file,factor_set,m,ewe_link,out_folder,parallel=T)

biomass_runs=get_ecosim_cx_biomass(cx_table, m,relative=T)
plot_ecosim_all_runs(biomass_runs,timesteps=(12*92):nrow(biomass_runs)-12)

plot(biomass_runs$'Large cod'[biomass_runs$timestep>12*93])


#Monte Carlo 200
factor_set=remove_level_ecosim_forcing(factor_set,"temp_bottom","default")
factor_set=remove_level_ecosim_forcing(factor_set,"temp_5m","default")
factor_set=remove_level_ecosim_forcing(factor_set,"temp_25m","default")
factor_set=remove_level_ecosim_forcing(factor_set,"temp_02to10_5m","default")

set.seed(323)
design_mc=sampler_random(factor_set,200)

cx_table_mc=run_ecosim_experiment(design_mc,model_file,factor_set,m,ewe_link,out_folder,parallel=T)

biomass_mc=get_ecosim_cx_biomass(cx_table_mc, m,relative=T)
#plot_ecosim_all_runs(biomass_mc,timesteps=(12*92):nrow(biomass_runs)-12)

biomass2050=biomass_mc[biomass_mc$timestep==1800,]
biomass2099=biomass_mc[biomass_mc$timestep==2400,]
hist(biomass2050$Kelp)

hist(biomass2099$Kelp)
