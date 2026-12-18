if (!isTRUE(getOption("phased.cost_runner", FALSE))) stop("Start with 1 Run costs.R.")
# 1. We load the packages for cost aggregation.
library(data.table)
library(dplyr)
library(tidyr)
library(ggplot2)
library(scales)
library(tools)
library(stringr)

# 2. We draw uniformly between the Advanced and Conservative ATB estimates for capital and fixed O&M costs.
# 3. We keep the scenario order even when the two cost estimates cross.
# 4. We use one draw per simulation, technology and component across all years and pathways.
# 5. We can interpolate discounted totals because the same draw applies in every year.
review_sample_atb <- function(fossil, nonfossil, simulations, seed = 20260906L) {
  f <- as.data.table(copy(fossil))[, .(Pathway, Technology=paste0("Fossil:",Fuel),
                                     Component=Cost_Type, Case=Scenario, Amount=NPV)]
  n <- as.data.table(copy(nonfossil))[, .(Pathway, Technology=paste0("Nonfossil:",Technology),
                                       Component=Cost_Type, Case=ATB_Scenario, Amount=NPV)]
  z <- rbindlist(list(f,n))[Component %in% c("CAPEX","FOM") & Case %in% c("Advanced","Conservative")]
  if (!nrow(z) || any(!is.finite(z$Amount))) stop("Missing/nonfinite ATB cost endpoints")
  z <- z[,.(Amount=sum(Amount)),by=.(Pathway,Technology,Component,Case)]
  b <- dcast(z,Pathway+Technology+Component~Case,value.var="Amount")
  if (!all(c("Advanced","Conservative") %in% names(b)) || anyNA(b)) stop("Both ATB endpoints are required for every cost key")
  ids <- sort(unique(as.character(simulations)))
  if (!length(ids) || anyNA(ids)) stop("Simulation IDs required")
  draws <- CJ(Simulation=ids,Technology=sort(unique(b$Technology)),Component=c("CAPEX","FOM"))
  # 6. We set a seed for each simulation, technology and component so the draws do not depend on row order or discount rate.
  # 7. We restore the caller’s random number settings when we finish.
  had_seed <- exists(".Random.seed",envir=.GlobalEnv,inherits=FALSE)
  if(had_seed) old_seed <- get(".Random.seed",envir=.GlobalEnv)
  old_kind <- RNGkind()
  on.exit({do.call(RNGkind,as.list(old_kind));if(had_seed) assign(".Random.seed",old_seed,envir=.GlobalEnv)
           else if(exists(".Random.seed",envir=.GlobalEnv,inherits=FALSE)) rm(".Random.seed",envir=.GlobalEnv)},add=TRUE)
  RNGkind("Mersenne-Twister","Inversion","Rejection")
  draws[, U := vapply(paste(seed,Simulation,Technology,Component,sep="|"),function(key) {
    local_seed <- strtoi(substr(digest::digest(key,algo="sha256",serialize=FALSE),1,7),16L)
    set.seed(local_seed); runif(1)
  },numeric(1))]
  x <- merge(b,draws,by=c("Technology","Component"),allow.cartesian=TRUE)
  x[, Amount:=Advanced+U*(Conservative-Advanced)]
  list(totals=x[,.(Amount=sum(Amount)/1e9),by=.(Simulation,Pathway,Component)],
       draws=draws,bounds=b,seed=seed)
}

# 8. We use the input and output folders selected by the cost runner.
folder_path <- Sys.getenv("PHASED_COST_INPUT_DIR")
output_path <- Sys.getenv("PHASED_COST_OUTPUT_DIR")
if (!nzchar(folder_path) || !dir.exists(folder_path) || !nzchar(output_path))
  stop("Set PHASED_COST_INPUT_DIR and PHASED_COST_OUTPUT_DIR for this discount-rate run")
dir.create(output_path, recursive=TRUE, showWarnings=FALSE)

# 9. We read component totals and leave the large facility records in their separate files.
required_tables <- c("CAPEX_Fixed_Fossil","CAPEX_Fixed_Non_Fossil","CAPEX_FOM_Imports",
 "VOM_Fossil_by_Simulation","VOM_Non_Fossil","Imports","Fuel_Fossil_per_Simulation",
 "Fuel_Non_Fossil","GHG_Emissions_per_simulation","Air_Emissions_Existing","Air_Emissions_New",
 "Unmet_demand","CAPEX_FOM_CAN_Hydro","CH4_CAN_Hydro")
csv_files <- file.path(folder_path,paste0(required_tables,".csv"))
if(any(!file.exists(csv_files)))stop("Missing required component totals: ",paste(basename(csv_files[!file.exists(csv_files)]),collapse=", "))
for(file in csv_files) {
 name <- file_path_sans_ext(basename(file))
 assign(name,fread(file),envir=environment())
}

# 10. We convert dollars to billions of dollars.
billion <- 1e9

# 11. We identify all simulations and pathways.
sims <- Imports %>%
  distinct(Simulation)
paths <- Imports %>%
  distinct(Pathway)

# 12. We calculate capital costs and fixed O&M for fossil plants.
total_CAPEX_FOM_Fossil <- CAPEX_Fixed_Fossil %>%
  rename(Cost_Category = Scenario) %>%
  group_by(Cost_Category, Pathway) %>%
  summarise(
    FOM = sum(ifelse(Cost_Type == "FOM", NPV, 0)),
    CAPEX = sum(ifelse(Cost_Type == "CAPEX", NPV, 0)),
    .groups = 'drop'
  ) %>%
  mutate(Technology = "Fossil Fuels")

# 13. We calculate intertie capital costs and fixed O&M.
total_CAPEX_FOM_Imports <- CAPEX_FOM_Imports %>%
  group_by(Pathway, Cost_Type) %>%
  summarise(FOM = sum(NPV_FOM), CAPEX = sum(NPV_CAPEX), .groups = 'drop') %>%
  rename(Cost_Category = Cost_Type)

mean_values <- total_CAPEX_FOM_Imports %>%
  group_by(Pathway) %>%
  summarise(FOM = mean(FOM), CAPEX = mean(CAPEX))

total_CAPEX_FOM_Imports <- total_CAPEX_FOM_Imports %>%
  bind_rows(mean_values %>% mutate(Cost_Category = "Mean")) %>%
  mutate(Technology = "Imports")

total_CAPEX_FOM_Imports <- total_CAPEX_FOM_Imports %>%
  mutate(Cost_Category = case_when(
    Cost_Category == "Lower" ~ "Advanced",
    Cost_Category == "Mean" ~ "Moderate",
    Cost_Category == "Upper" ~ "Conservative",
    TRUE ~ Cost_Category
  ))

# 14. We calculate capital costs and fixed O&M for non-fossil technologies.
total_CAPEX_Fixed_Non_Fossil <- CAPEX_Fixed_Non_Fossil %>%
  group_by(Pathway, ATB_Scenario, Technology) %>%
  summarise(
    FOM = sum(ifelse(Cost_Type == "FOM", NPV, 0)),
    CAPEX = sum(ifelse(Cost_Type == "CAPEX", NPV, 0)),
    .groups = 'drop'
  ) %>%
  rename(Cost_Category = ATB_Scenario)

# 15. We combine the plant and intertie estimates.
total_CAPEX_FOM <- bind_rows(total_CAPEX_FOM_Fossil, total_CAPEX_Fixed_Non_Fossil, total_CAPEX_FOM_Imports)

total_CAPEX_FOM <- total_CAPEX_FOM %>%
  group_by(Pathway, Cost_Category) %>%
  summarize(
    FOM_bUSD = sum(FOM)/billion,
    CAPEX_bUSD = sum(CAPEX)/billion,
    .groups = 'drop'
  )

total_CAPEX_FOM <- total_CAPEX_FOM %>%
  group_by(Pathway) %>%
  summarize(
    FOM_mean_bUSD = mean(FOM_bUSD),
    FOM_max_bUSD = max(FOM_bUSD),
    FOM_min_bUSD = min(FOM_bUSD),
    CAPEX_mean_bUSD = mean(CAPEX_bUSD),
    CAPEX_max_bUSD = max(CAPEX_bUSD),
    CAPEX_min_bUSD = min(CAPEX_bUSD),
    .groups = 'drop'
  )

# 16. We apply the cost cases to each simulation.
total_CAPEX_FOM <- total_CAPEX_FOM %>%
  tidyr::crossing(sims) %>%
  select(Simulation, everything())

total_CAPEX <- total_CAPEX_FOM %>%
  select(Simulation, Pathway,
         CAPEX_mean_bUSD,
         CAPEX_max_bUSD,
         CAPEX_min_bUSD)

# 17. We summarize fixed O&M separately.
total_FOM  <- total_CAPEX_FOM %>%
  select(Simulation, Pathway,
         FOM_mean_bUSD,
         FOM_max_bUSD,
         FOM_min_bUSD)

# 18. We draw ATB costs for each simulation and price interties separately.
# 19. We store each draw in the mean columns and the case bounds in the minimum and maximum columns.
atb_sample <- review_sample_atb(CAPEX_Fixed_Fossil,CAPEX_Fixed_Non_Fossil,sims$Simulation)
for (component in c("CAPEX","FOM")) {
  sampled <- atb_sample$totals[Component==component]
  fixed_import <- as.data.table(total_CAPEX_FOM_Imports)[,
    .(Fixed_import=mean(get(component))/billion),by=Pathway]
  target <- as.data.table(if(component=="CAPEX") total_CAPEX else total_FOM)
  target[,Simulation:=as.character(Simulation)]
  target <- merge(target,sampled[,.(Simulation,Pathway,Amount)],by=c("Simulation","Pathway"),all.x=TRUE)
  target <- merge(target,fixed_import,by="Pathway",all.x=TRUE)
  if(anyNA(target)) stop("Missing sampled CAPEX/FOM or fixed import cost key")
  target[,(paste0(component,"_mean_bUSD")):=Amount+Fixed_import]
  target[,c("Amount","Fixed_import"):=NULL]
  # 20. We match the simulation ID format in the other component tables.
  target[,Simulation:=sims$Simulation[match(Simulation,as.character(sims$Simulation))]]
  if(component=="CAPEX") total_CAPEX <- target else total_FOM <- target
}
fwrite(atb_sample$draws,file.path(output_path,"ATB_CAPEX_FOM_Common_Draws.csv"))
fwrite(atb_sample$bounds,file.path(output_path,"ATB_CAPEX_FOM_Endpoint_NPVs.csv"))
writeLines(paste("Seed",atb_sample$seed,"; uniform trajectory interpolation; revised mean columns contain trial draws"),
           file.path(output_path,"ATB_CAPEX_FOM_Sampling.txt"))
# 21. We calculate variable O&M for fossil plants.
total_VOM_Fossil <- VOM_Fossil_by_Simulation %>%
  group_by(Simulation, Pathway, scenario) %>%
  summarise(VOM = sum(NPV), .groups = 'drop') %>%
  rename(Cost_Category = scenario)
total_VOM_Fossil <- total_VOM_Fossil %>%
  mutate(Technology = "Fossil Fuels")

# 22. We calculate variable O&M for non-fossil technologies.
total_VOM_Non_Fossil <- VOM_Non_Fossil %>%
  group_by(Simulation, Pathway, ATB_Scenario, Technology) %>%
  summarise(VOM = sum(NPV), .groups = 'drop') %>%
  rename(Cost_Category = ATB_Scenario) %>%
  mutate(Technology = case_when(
    Technology == "Bio.gen" ~ "Biopower",
    Technology == "SMR.gen" ~ "SMR",
    Technology == "Nuclear.gen" ~ "Nuclear",
    TRUE ~ Technology
  ))

# 23. We combine variable O&M across technologies.
total_VOM <- bind_rows(total_VOM_Fossil, total_VOM_Non_Fossil)
total_VOM <- total_VOM %>%
  group_by(Simulation, Pathway, Cost_Category) %>%
  summarize(
    VOM_bUSD = sum(VOM),
    .groups = 'drop'
  )

total_VOM <- total_VOM %>%
  group_by(Simulation, Pathway) %>%
  summarize(
    VOM_max_bUSD = max(VOM_bUSD)/billion,
    VOM_mean_bUSD = mean(VOM_bUSD)/billion,
    VOM_min_bUSD = min(VOM_bUSD)/billion,
    .groups = 'drop'
  )

# 24. We sum electricity purchases by simulation, pathway and price case.
total_Imports <- Imports %>%
  group_by(Simulation, Pathway, Cost_Type) %>%
  summarise(Imports = sum(NPV), .groups = 'drop') %>%
  rename(Cost_Category = Cost_Type)
mean_values <- total_Imports %>%
  group_by(Simulation, Pathway) %>%
  summarise(Imports = mean(Imports))
total_Imports <- total_Imports %>%
  bind_rows(mean_values %>% mutate(Cost_Category = "Mean"))

total_Imports <- total_Imports %>%
  group_by(Simulation, Pathway) %>%
  summarize(
    Imports_max_bUSD = max(Imports)/billion,
    Imports_mean_bUSD = mean(Imports)/billion,
    Imports_min_bUSD = min(Imports)/billion,
    .groups = 'drop'
  )

# 25. We retain purchases from New York and New Brunswick in B3(2).
B3_rows <- Imports %>%
  filter(Pathway == "B3")
B3_2_Imports <- B3_rows %>%
  mutate(Pathway = "B3",
         NPV = ifelse(Jurisdiction == "QC", 0, NPV))
B3_2_Imports <- B3_2_Imports %>%
  group_by(Simulation, Pathway, Cost_Type) %>%
  summarise(Imports = sum(NPV), .groups = 'drop') %>%
  rename(Cost_Category = Cost_Type)
mean_values <- B3_2_Imports %>%
  group_by(Simulation, Pathway) %>%
  summarise(Imports = mean(Imports))
B3_2_Imports <- B3_2_Imports %>%
  bind_rows(mean_values %>% mutate(Cost_Category = "Mean"))
B3_2_Imports <- B3_2_Imports %>%
  group_by(Simulation, Pathway) %>%
  summarize(
    CAN_Imports_adj_max_bUSD = max(Imports)/billion,
    CAN_Imports_adj_mean_bUSD = mean(Imports)/billion,
    CAN_Imports_adj_min_bUSD = min(Imports)/billion,
    .groups = 'drop'
  )

# 26. We calculate fossil fuel costs.
scenarios <- c("Advanced", "Conservative", "Moderate")
total_Fuel_Fossil <- Fuel_Fossil_per_Simulation %>%
  group_by(Simulation, Pathway) %>%
  summarise(
    Fuel_bUSD = sum_NPV,
    .groups = "drop"
  ) %>%
  crossing(Cost_Scenario = scenarios)

# 27. We calculate non-fossil fuel costs.
total_Fuel_Non_Fossil <- Fuel_Non_Fossil %>%
  group_by(Simulation, Pathway, ATB_Scenario) %>%
  summarise(Fuel_bUSD = sum(NPV)/billion, .groups = "drop") %>%
  rename(Cost_Scenario = ATB_Scenario)

total_Fuel <- bind_rows(total_Fuel_Non_Fossil, total_Fuel_Fossil)
total_Fuel <- total_Fuel %>%
  group_by(Simulation, Pathway, Cost_Scenario) %>%
  summarise(Fuel_bUSD = sum(Fuel_bUSD),
            .groups = "drop")

total_Fuel <- total_Fuel %>%
  group_by(Simulation, Pathway,) %>%
  summarize(
    Fuel_mean_bUSD = mean(Fuel_bUSD),
    Fuel_max_bUSD = max(Fuel_bUSD),
    Fuel_min_bUSD = min(Fuel_bUSD),
    .groups = 'drop'
  )

# 28. We include greenhouse gas damages.
total_GHG_Emissions <- GHG_Emissions_per_simulation %>%
  group_by(Simulation, Pathway) %>%
  summarize(
    GHG_mean_bUSD = mean(NPV)/billion,
    GHG_max_bUSD = max(NPV)/billion,
    GHG_min_bUSD = min(NPV)/billion,
    .groups = 'drop'
  )

# 29. We check the existing and new plant results for duplicate records and invalid costs.
if (!exists("Air_Emissions_New")) stop("Air_Emissions_New.csv is required; do not silently omit new-unit damages")
for (air_table in list(Air_Emissions_Existing,Air_Emissions_New)) {
  if (anyDuplicated(as.data.frame(air_table)[c("Simulation","Pathway")])) stop("Duplicate air-damage simulation/pathway key")
  if (any(!is.finite(air_table$NPV))) stop("Nonfinite air-damage NPV")
}
# 30. We sum air pollution damages from existing and new plants within each simulation.
total_Air_Emissions <- bind_rows(Air_Emissions_Existing,Air_Emissions_New) %>%
  group_by(Simulation, Pathway) %>%
  summarize(
    Air_emissions_mean_bUSD = sum(NPV)/billion,
    Air_emissions_max_bUSD = sum(NPV)/billion,
    Air_emissions_min_bUSD = sum(NPV)/billion,
    .groups = 'drop'
  )

# 31. We include the cost of unmet demand.
total_Unmet_demand <- Unmet_demand %>%
  group_by(Simulation, Pathway) %>%
  summarize(
    Unmet_demand_mean_bUSD = mean(NPV)/billion,
    Unmet_demand_max_bUSD = max(NPV)/billion,
    Unmet_demand_min_bUSD = min(NPV)/billion,
    .groups = 'drop'
  )

# 32. We include Canadian hydropower costs in B3(2).
total_CAN_range <- CAPEX_FOM_CAN_Hydro %>%
# 33. We keep capital and operating cost bounds paired by simulation.
  group_by(Simulation) %>%
  summarise(
# 34. We keep separate hydro VOM at zero because Module 12 includes it in annual O&M.
    CAN_VOM_max_bUSD = max(NPV_VOM) / billion,
    CAN_VOM_mean_bUSD = mean(NPV_VOM) / billion,
    CAN_VOM_min_bUSD = min(NPV_VOM) / billion,
    CAN_CAPEX_max_bUSD = max(NPV_CAPEX) / billion,
    CAN_CAPEX_mean_bUSD = mean(NPV_CAPEX) / billion,
    CAN_CAPEX_min_bUSD = min(NPV_CAPEX) / billion,
    CAN_FOM_max_bUSD   = max(NPV_FOM)   / billion,
    CAN_FOM_mean_bUSD  = mean(NPV_FOM)   / billion,
    CAN_FOM_min_bUSD   = min(NPV_FOM)   / billion,
    .groups = "drop"
  ) %>%
  mutate(Pathway = "B3")
total_CAN_CH4_range <- CH4_CAN_Hydro %>%
  group_by(Simulation) %>%
  summarise(
    CAN_CH4_max_bUSD  = NPV_CH4_Upper / billion,
    CAN_CH4_mean_bUSD = (NPV_CH4_Lower + NPV_CH4_Upper) / 2 / billion,
    CAN_CH4_min_bUSD  = NPV_CH4_Lower / billion,
    .groups = "drop"
  ) %>%
  mutate(Pathway = "B3")

# 35. We combine hydropower costs and methane damages.
total_CAN <- dplyr::left_join(
  total_CAN_range,
  total_CAN_CH4_range,
  by = c("Simulation","Pathway")
)
# 36. We check that each simulation has one complete set of Canadian costs.
stopifnot(setequal(total_CAN$Simulation,sims$Simulation),!anyDuplicated(total_CAN[c("Simulation","Pathway")]),!anyNA(total_CAN))

total_CAN <- merge(B3_2_Imports, total_CAN, by = c("Simulation","Pathway"))

# 37. We sample the remaining cost ranges and add them to the same simulation.
if (isTRUE(getOption("phased.sample_cost_ranges", TRUE))) {
 source(file.path(review_root,"3 Total Costs/8 Total Costs/Cost_coefficient_sampling.R"),local=TRUE)
 coefficient_inputs <- mget(c("VOM_Fossil_by_Simulation","VOM_Non_Fossil","Fuel_Non_Fossil",
  "Imports","CAPEX_FOM_Imports","CAPEX_FOM_CAN_Hydro","CH4_CAN_Hydro"),inherits=FALSE)
 coefficient_sample <- sample_cost_ranges(coefficient_inputs,sims$Simulation)
 sampled_costs <- copy(coefficient_sample$totals)
 for(k in c("CAPEX","FOM")) {
  combined <- rbindlist(list(sampled_costs[Component==k],atb_sample$totals[Component==k]))[,.(Amount=sum(Amount)),by=.(Simulation,Pathway,Component)]
  if(k=="CAPEX")total_CAPEX<-replace_sample(total_CAPEX,combined,k) else total_FOM<-replace_sample(total_FOM,combined,k)
 }
 total_VOM <- replace_sample(total_VOM,sampled_costs,"VOM")
 # 38. We use the oil draw already applied in Module 6 and the fixed coal, gas and wood fuel prices.
 fixed_fuel_costs_drawn <- as.data.table(Fuel_Fossil_per_Simulation)[,.(Simulation=as.character(Simulation),Pathway,Component="Fuel",Amount=sum_NPV)]
 fuel_costs_drawn <- rbindlist(list(sampled_costs[Component=="Fuel"],fixed_fuel_costs_drawn))[,.(Amount=sum(Amount)),by=.(Simulation,Pathway,Component)]
 total_Fuel <- replace_sample(total_Fuel,fuel_costs_drawn,"Fuel")
 total_Imports <- replace_sample(total_Imports,sampled_costs,"Imports")
 for(k in c("CAN_CAPEX","CAN_FOM","CAN_VOM","CAN_CH4"))total_CAN<-replace_sample(total_CAN,sampled_costs,k)
 # 39. We use the same price draws for both B3 cases and replace only Québec purchases with Canadian costs.
 import_link_costs <- coefficient_sample$details[Component=="Imports",.(Simulation,Pathway,Jurisdiction=sub("Purchase:","",Technology,fixed=TRUE),Cost=Amount)]
 adjusted_import_costs <- import_link_costs[Pathway=="B3" & Jurisdiction!="QC",.(Amount=sum(Cost)),by=.(Simulation,Pathway)]
 adjusted_import_costs[,Component:="CAN_Imports_adj"]
 total_CAN <- replace_sample(total_CAN,adjusted_import_costs,"CAN_Imports_adj")
 fwrite(import_link_costs,file.path(output_path,"Import_link_draws.csv"))
 fwrite(coefficient_sample$draws,file.path(output_path,"Additional_cost_common_draws.csv"))
 fwrite(coefficient_sample$details,file.path(output_path,"Additional_cost_samples.csv"))
 fwrite(data.table(Version="bounded_coefficients_v1",Distribution="Uniform interpolation between endpoints, including the oil fuel draw in Module 6",
  Fixed="Coal, gas and wood fuel prices; AP4 damage coefficients; GHG schedules within each rate; unmet-demand value",
  Pairing="Shared by simulation/technology/component across pathways, years, batches and rates"),file.path(output_path,"Cost_sampling_settings.csv"))
}

full_grid <- expand_grid(
  Simulation = sims$Simulation,
  Pathway    = paths$Pathway
)
total_CAN_full <- full_grid %>%
  left_join(total_CAN, by = c("Simulation","Pathway"))
total_CAN_full <- total_CAN_full %>%
  mutate(
    across(
      starts_with("CAN_"),
      ~ replace_na(.x, 0)
    )
  )

# 40. We collect the cost components for each simulation and pathway.
sim_lists <- list(
  CAPEX   = total_CAPEX,
  FOM     = total_FOM,
  VOM     = total_VOM,
  Fuel    = total_Fuel,
  Imports = total_Imports,
  GHG     = total_GHG_Emissions,
  Air     = total_Air_Emissions,
  Unmet   = total_Unmet_demand,
  CAN     = total_CAN_full
)

# 41. We match every component by simulation and pathway.
All_Costs <- purrr::reduce(sim_lists, full_join, by = c("Simulation","Pathway"))
# 42. We save incomplete rows for review and stop if any components are missing.
if (any(!complete.cases(All_Costs))) {
  write.csv(All_Costs[!complete.cases(All_Costs), ],
            file.path(output_path, "Incomplete_Cost_Rows.csv"), row.names = FALSE)
  stop("Incomplete cost components: inspect Incomplete_Cost_Rows.csv before reporting results.")
}

# 43. We use the same B3 dispatch for two cost cases.
B3_base <- All_Costs %>% filter(Pathway == "B3")

# 44. We include electricity purchases and exclude Canadian hydropower costs in B3(1).
B3_1_rows <- B3_base %>%
  mutate(
    Pathway = "B3(1)",
    across(starts_with("CAN_"), ~ 0)
  )

# 45. We include Canadian hydropower costs and the adjusted import bill in B3(2).
B3_2_rows <- B3_base %>%
  mutate(
    Pathway = "B3(2)",
    across(starts_with("Imports"), ~ 0)
  )

# 46. We replace the single B3 entry with the two cases.
All_Costs_final <- All_Costs %>%
  filter(Pathway != "B3") %>%
  bind_rows(B3_1_rows, B3_2_rows) %>%
  arrange(Simulation, Pathway)

# 47. We sum each set of cost columns separately.
All_Costs_final <- All_Costs_final %>%
  mutate(
    Total_Costs_mean_bUSD = rowSums(select(., ends_with("_mean_bUSD")), na.rm = TRUE),
    Total_Costs_max_bUSD  = rowSums(select(., ends_with("_max_bUSD")),  na.rm = TRUE),
    Total_Costs_min_bUSD  = rowSums(select(., ends_with("_min_bUSD")),  na.rm = TRUE)
  )
# 48. We retain simulations that cover all pathways.
all_paths <- All_Costs_final %>%
  distinct(Pathway) %>%
  nrow()
All_Costs_final <- All_Costs_final %>%
  group_by(Simulation) %>%
  filter(n_distinct(Pathway) == all_paths) %>%
  ungroup()
# 49. We compare each pathway to B1 within the same simulation.
All_Costs_final <- All_Costs_final %>%
  group_by(Simulation) %>%
  mutate(
    # 50. We find the B1 totals.
    B1_mean = Total_Costs_mean_bUSD[Pathway == "B1"],
    B1_max  = Total_Costs_max_bUSD[Pathway == "B1"],
    B1_min  = Total_Costs_min_bUSD[Pathway == "B1"],
    # 51. We subtract the corresponding B1 values.
    B1_Diff_mean_bUSD = Total_Costs_mean_bUSD - B1_mean,
    B1_Diff_max_bUSD  = Total_Costs_max_bUSD  - B1_max,
    B1_Diff_min_bUSD  = Total_Costs_min_bUSD  - B1_min
  ) %>%
  ungroup() %>%
  # 52. We drop the temporary reference columns.
  select(-B1_mean, -B1_max, -B1_min)

# 53. We save the cost components, totals and differences for each simulation.
write.csv(All_Costs_final,  file = file.path(output_path, "All_Costs_per_Simulation.csv"), row.names = FALSE)

# 54. We group component estimates for the separate summary analysis.
long_data <- All_Costs_final %>%
  # 55. We select the costs in billions of dollars.
  select(Pathway, Simulation, ends_with("_bUSD")) %>%
  # 56. We separate the cost category from the statistic.
  pivot_longer(
    cols          = -c(Pathway, Simulation),
    names_to      = c("Cost_Type", "Statistic"),
    names_pattern = "(.*)_(mean|min|max)_bUSD",
    values_to     = "Cost_bUSD"
  ) %>%
  # 57. We group the Canadian costs with the corresponding components.
  mutate(
    Cost_Type = case_when(
      Cost_Type == "Air_emissions"           ~ "Air Emissions",
      Cost_Type == "Unmet_demand"            ~ "Unmet Demand Penalty",
      Cost_Type == "VOM"                     ~ "Variable O&M",
      Cost_Type == "FOM"                     ~ "Fixed O&M",
      Cost_Type == "CAPEX"                   ~ "CAPEX",
      Cost_Type == "Fuel"                    ~ "Fuel",
      Cost_Type == "Imports"                 ~ "Imports",
      Cost_Type == "GHG"                     ~ "GHG Emissions",
      str_detect(Cost_Type, "CAN_CAPEX")     ~ "CAPEX",
      str_detect(Cost_Type, "CAN_FOM")       ~ "Fixed O&M",
      str_detect(Cost_Type, "CAN_CH4")       ~ "GHG Emissions",
      str_detect(Cost_Type, "CAN_Imports_adj") ~ "Imports",
      TRUE                                   ~ Cost_Type
    )
  ) %>%
  # 58. We exclude the paired B1 differences from the cost breakdown.
  filter(Cost_Type != "B1_Diff") %>%
  # 59. We sum each component within its category.
  group_by(Pathway, Simulation, Cost_Type, Statistic) %>%
  summarise(
    Cost_bUSD = sum(Cost_bUSD, na.rm = TRUE),
    .groups   = "drop"
  )

# 60. We flag unusual totals using the interquartile range and retain them for review.
# 61. We use the central total for this check and treat case bounds separately.
outlier_sims <- All_Costs_final %>%
  group_by(Pathway, Simulation) %>%
  summarise(total_cost = sum(Total_Costs_mean_bUSD), .groups = "drop") %>%
  group_by(Pathway) %>%
  mutate(
    Q1    = quantile(total_cost, 0.25),
    Q3    = quantile(total_cost, 0.75),
    IQR   = Q3 - Q1,
    lower = Q1 - 1.5 * IQR,
    upper = Q3 + 1.5 * IQR
  ) %>%
  filter(total_cost < lower | total_cost > upper) %>%
  distinct(Simulation) %>%
  pull(Simulation)

# 62. We retain all complete simulations regardless of cost.
write.csv(data.frame(Simulation = outlier_sims),
          file.path(output_path, "IQR_Flagged_Simulations.csv"), row.names = FALSE)
# 63. We summarize the full sample.
combined_ranges <- long_data %>%
  group_by(Pathway, Cost_Type, Statistic) %>%
  summarise(
    Cost_bUSD = mean(Cost_bUSD, na.rm = TRUE),
    .groups   = "drop"
  )

write.csv(combined_ranges,  file = file.path(output_path, "All_Costs.csv"), row.names = FALSE)

# 64. We calculate additional pathway summaries.

All_Costs_final_summary <- All_Costs_final %>%
  group_by(Pathway) %>%
  summarize(
    B1_Diff_mean_bUSD = mean(B1_Diff_mean_bUSD),
    B1_Diff_max_bUSD = mean(B1_Diff_max_bUSD),
    B1_Diff_min_bUSD = mean(B1_Diff_min_bUSD),
    .groups = 'drop'
  )

# 65. We compare total costs by pathway.
stack_data <- All_Costs_final %>%
  group_by(Pathway) %>%
  summarise(
    CAPEX      = mean(CAPEX_mean_bUSD,        na.rm = TRUE),
    FOM        = mean(FOM_mean_bUSD,          na.rm = TRUE),
    VOM        = mean(VOM_mean_bUSD,          na.rm = TRUE),
    Fuel       = mean(Fuel_mean_bUSD,         na.rm = TRUE),
    Imports    = mean(Imports_mean_bUSD,      na.rm = TRUE),
    GHG        = mean(GHG_mean_bUSD,          na.rm = TRUE),
    Air        = mean(Air_emissions_mean_bUSD, na.rm = TRUE),
    Unmet      = mean(Unmet_demand_mean_bUSD, na.rm = TRUE),
    CAN_Cost   = mean(CAN_CAPEX_mean_bUSD + CAN_FOM_mean_bUSD + CAN_CH4_mean_bUSD, na.rm = TRUE)
  ) %>%
  pivot_longer(
    cols      = -Pathway,
    names_to  = "Cost_Type",
    values_to = "Cost_bUSD"
  ) %>%
  mutate(Statistic = "mean")

cost_stats <- All_Costs_final %>%
  group_by(Pathway) %>%
  summarise(
    min_cost  = min(Total_Costs_min_bUSD, na.rm = TRUE),
    mean_cost = mean(Total_Costs_mean_bUSD, na.rm = TRUE),
    max_cost  = max(Total_Costs_max_bUSD, na.rm = TRUE)
  )

format_cost <- function(x) {
  paste0("$", format(round(x,1), big.mark = ","), " B")
}

plot_total_costs <- ggplot() +
  # 66. We stack the mean costs by component.
  geom_bar(
    data     = stack_data %>% filter(Statistic == "mean"),
    aes(x     = Pathway,
        y     = Cost_bUSD,
        fill  = Cost_Type),
    stat     = "identity",
    position = "stack"
  ) +
  # 67. We show the minimum and maximum case totals.
  geom_errorbar(
    data = cost_stats,
    aes(
      x    = Pathway,
      ymin = min_cost,
      ymax = max_cost
    ),
    width = 0.2,
    color = "black"
  ) +
  # 68. We label the upper bound.
  geom_text(
    data = cost_stats,
    aes(
      x     = Pathway,
      y     = max_cost,
      label = format_cost(max_cost)
    ),
    vjust = -0.5,
    size  = 5
  ) +
  # 69. We label the lower bound.
  geom_text(
    data = cost_stats,
    aes(
      x     = Pathway,
      y     = min_cost,
      label = format_cost(min_cost)
    ),
    vjust =  1.5,
    size  = 5
  ) +
  # 70. We set the axis and legend labels.
  labs(
    title = "Total 2024-NPV for Decarbonization Pathways in New England [2025–2050]",
    x     = "Pathway",
    y     = "NPV (billions-USD 2024)"
  ) +
  theme_minimal() +
  scale_fill_viridis_d() +
  scale_y_continuous(labels = comma) +
  theme(
    plot.title     = element_text(size = 18, face = "bold"),
    axis.title.x   = element_text(size = 16, face = "bold"),
    axis.title.y   = element_text(size = 18, face = "bold"),
    axis.text.x    = element_text(size = 12),
    axis.text.y    = element_text(size = 14),
    legend.title   = element_text(size = 14),
    legend.text    = element_text(size = 12)
  )

print(plot_total_costs)

# 71. We compare direct costs per household in New England.
# 72. We use the 2023 American Community Survey one-year household estimate from Census Reporter.
households_NE <- 6153123
# 73. We add capital, O&M, fuel and import costs by row.
direct_diffs <- All_Costs_final %>%
  mutate(
    Direct_mean_bUSD = CAPEX_mean_bUSD
    + FOM_mean_bUSD
    + VOM_mean_bUSD
    + Fuel_mean_bUSD
    + Imports_mean_bUSD,
    Direct_max_bUSD  = CAPEX_max_bUSD
    + FOM_max_bUSD
    + VOM_max_bUSD
    + Fuel_max_bUSD
    + Imports_max_bUSD,
    Direct_min_bUSD  = CAPEX_min_bUSD
    + FOM_min_bUSD
    + VOM_min_bUSD
    + Fuel_min_bUSD
    + Imports_min_bUSD
  ) %>%
  # 74. We identify direct costs for A in each simulation.
  group_by(Simulation) %>%
  mutate(
    A_Direct_mean = Direct_mean_bUSD[Pathway == "A"],
    A_Direct_max  = Direct_max_bUSD[Pathway == "A"],
    A_Direct_min  = Direct_min_bUSD[Pathway == "A"]
  ) %>%
  ungroup() %>%
  # 75. We subtract the cost of A from each pathway.
  mutate(
    Diff_direct_mean = Direct_mean_bUSD - A_Direct_mean,
    Diff_direct_max  = Direct_max_bUSD  - A_Direct_max,
    Diff_direct_min  = Direct_min_bUSD  - A_Direct_min
  ) %>%
  select(Simulation, Pathway,
         Diff_direct_mean, Diff_direct_min, Diff_direct_max)

# 76. We summarize the paired differences across simulations.
summary_direct <- direct_diffs %>%
  group_by(Pathway) %>%
  summarise(
    Mean_Diff_direct = mean(Diff_direct_mean),
    Min_Diff_direct  = mean(Diff_direct_min),
    Max_Diff_direct  = mean(Diff_direct_max),
    .groups = "drop"
  )

# 77. We express the differences as monthly costs per household.
annual_per_hh <- summary_direct %>%
  mutate(
    # 78. We convert billions of dollars to dollars.
    Annual_Mean_USD         = Mean_Diff_direct * 1e9,
    Annual_Min_USD          = Min_Diff_direct  * 1e9,
    Annual_Max_USD          = Max_Diff_direct  * 1e9,
    # 79. We divide the total by the number of households and months.
    Mean_per_HH_per_Month   = Annual_Mean_USD / households_NE / 12 /25,
    Min_per_HH_per_Month    = Annual_Min_USD  / households_NE / 12 /25,
    Max_per_HH_per_Month    = Annual_Max_USD  / households_NE / 12 /25
  ) %>%
  select(
    Pathway,
    Mean_Diff_direct_bUSD   = Mean_Diff_direct,
    Min_Diff_direct_bUSD    = Min_Diff_direct,
    Max_Diff_direct_bUSD    = Max_Diff_direct,
    Mean_per_HH_per_Month,
    Min_per_HH_per_Month,
    Max_per_HH_per_Month
  )

