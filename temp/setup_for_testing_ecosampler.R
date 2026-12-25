ewe_link=connect_to_ewe("C:/Users/ANC/OneDrive - NIVA/Projects/2025/2025CLIMAX/WP1/TestRunConsole/EwERunConsole-1.0.64/EwERunConsole.exe")

xml_model=paste0(system.file('extdata', package = 'ecocx'),"/anchovy_bay_ecosim_ecosampler_ex.eiixml")
#xml_model="C:\\Users\\ANC\\OneDrive - NIVA\\Projects\\2025\\2025CLIMAX\\WP1\\Test_psfj_model\\final_model_sustainability.eiixml"
m=load_model_from_xml(xml_model)
factor_set=new_ecosim_factor_set(m)

factor_set=add_factor_ecosampler(factor_set,m)
factor_set=remove_factor_ecosampler(factor_set)

factor_set=add_factor_ecosampler(factor_set,m,sampleIDs=as.character(1:10))


summary(factor_set)
