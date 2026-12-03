# Independent, conditional teaching calculations; not a certified project calculator.
# Usage: Rscript soil_leakage_code.R [input-directory] [output-directory]
args <- commandArgs(trailingOnly=TRUE)
input <- if(length(args)) args[1] else '.'
output <- if(length(args)>1) args[2] else file.path(input,'soil-results')
dir.create(output,recursive=TRUE,showWarnings=FALSE)
p <- read.csv(file.path(input,'soil-scenario-inputs.csv'),stringsAsFactors=FALSE)
stopifnot(!anyDuplicated(p$parameter),all(is.finite(p$value)))
x <- setNames(p$value,p$parameter)
amendment <- function(mass,carbon) mass*carbon*.12*44/12
vm <- function(baseline,project,mitigation,supply,newland,yield,carbon,emissions,prior,years) {
 stopifnot(all(yield>0),years>0)
 # Preserve signed commodity changes until aggregation, then floor the land total.
 land <- max(sum((baseline-project-mitigation)*supply*newland/yield),0)
 cumulative <- land*carbon*44/12+emissions
 c(land=land,cumulative=cumulative,annual=max(cumulative-prior,0)/years)
}
iso <- function(ppp,psp,area,supply,newland,yield,carbon) {
 stopifnot(sum(ppp*area)>0,all(yield>0))
 expected <- sum(ppp*area)
 gross <- sum(pmax(ppp-psp,0)*area)
 surplus <- sum(pmax(psp-1.03*ppp,0)*area)
 net <- max(gross-surplus,0)
 gross_rate <- gross/expected; net_rate <- net/expected
 # No exemption assumed; numerical emission deduction withheld if issuance suspended.
 status <- if(gross_rate>.15+1e-12) 'Suspended unless prescribed exception accepted' else if(net_rate<=.03+1e-12) 'Within materiality threshold' else 'Conditional quantification'
 land <- if(gross_rate>.15+1e-12) NA_real_ else if(net_rate<=.03+1e-12) 0 else net*supply*newland/yield
 list(expected=expected,gross=gross,surplus=surplus,net=net,gross_rate=gross_rate,net_rate=net_rate,land=land,deduction=land*carbon,status=status)
}
car <- function(baseline_ratio,project_ratio,area,benefit) {
 stopifnot(sum(area)>0)
 fraction <- max(sum((baseline_ratio-project_ratio)*area)/sum(area)-.05,0)
 c(fraction=fraction,deduction=fraction*benefit)
}
gs <- function(baseline_yield,previous_minimum,current_yield,area,impacts,attributed=TRUE) {
 stopifnot(baseline_yield>0)
 land <- if(attributed) max(previous_minimum-current_yield,0)/baseline_yield*area else 0
 c(land=land,deduction=land*sum(impacts))
}
run <- function(current_yield) {
 baseline <- x['area']*x['baseline_yield']; project <- x['area']*current_yield
 carbon <- x['vm_biomass_loss']+x['vm_reference_soc']*(1-x['vm_soil_factor'])
 v <- vm(baseline,project,x['mitigation_production'],x['vm_supply'],x['vm_new_land'],x['replacement_yield'],carbon,x['mitigation_emissions'],x['prior_leakage'],x['verification_years'])
 # Fixed regional baseline mean times ratio of summed yields; constant years here.
 ppp <- x['baseline_yield']; psp <- x['regional_baseline_yield']*current_yield/x['regional_project_yield']
 i <- iso(ppp,psp,x['area'],x['iso_supply'],x['iso_new_land'],x['replacement_yield'],x['iso_carbon_factor'])
 c <- car(x['baseline_yield']/x['regional_baseline_yield'],current_yield/x['regional_project_yield'],x['area'],x['car_benefit'])
 g <- gs(x['baseline_yield'],x['baseline_yield'],current_yield,x['area'],x[c('GS_biomass_loss','GS_soc_loss','GS_fertilizer','GS_energy')])
 # unname avoids inherited input-vector names changing output-column identifiers.
 data.frame(project_yield=current_yield,vm_land=unname(v[1]),vm_cumulative=unname(v[2]),vm_annual=unname(v[3]),iso_land=unname(i$land),iso_deduction=unname(i$deduction),iso_status=i$status,car_fraction=unname(c[1]),car_deduction=unname(c[2]),gs_land=unname(g[1]),gs_deduction=unname(g[2]))
}
result <- run(x['project_yield'])
write.csv(result,file.path(output,'soil-leakage-scenarios.csv'),row.names=FALSE,na='NA')
sensitivity <- do.call(rbind,lapply(seq(4,5.5,by=.05),run))
write.csv(sensitivity,file.path(output,'soil-yield-sensitivity.csv'),row.names=FALSE,na='NA')
historical <- data.frame(item=c('PAI7627 amendment calculation','2021 reported total leakage','2022 reported total leakage','2023 reported total leakage'),tCO2e=c(amendment(69.3,.114),698.76,19875.60,76040.96),evidence=c('Reconstructed from MR Table5-13 inputs; rounds to3.48','Reported MR Table5-21; not reconstructed','Reported MR Table5-21; not reconstructed','Reported MR Table5-21; not reconstructed'))
write.csv(historical,file.path(output,'soil-documented-leakage.csv'),row.names=FALSE)
scope <- data.frame(pathway='VM0032 sustainable grasslands',deduction_tCO2e=NA_real_,status='Not applicable to selected cropland case; livestock displacement and market modules not evaluated')
write.csv(scope,file.path(output,'soil-scope-exclusions.csv'),row.names=FALSE,na='NA')
stopifnot(abs(amendment(69.3,.114)-3.476088)<1e-10)
stopifnot(abs(sum(historical$tCO2e[2:4])-96615.32)<1e-8)
stopifnot(abs(result$vm_cumulative-638)<1e-8,abs(result$vm_annual-127.6)<1e-8)
stopifnot(abs(result$iso_deduction-100)<1e-8,abs(result$car_deduction-50)<1e-8,abs(result$gs_deduction-300)<1e-8)
stopifnot(iso(5,4.85,100,.5,.2,5,100)$deduction==0)
stopifnot(is.na(iso(5,4.2,100,.5,.2,5,100)$deduction))
stopifnot(!is.na(iso(5,4.25,100,.5,.2,5,100)$deduction))
stopifnot(vm(c(100,100),c(50,150),c(0,0),1,1,5,58,0,0,5)[1]==0)
stopifnot(vm(100,90,0,.75,.4,5,58,0,1000,5)[3]==0)
stopifnot(gs(5,4.5,4.7,100,30)[2]==0)
cat('Soil examples, threshold checks, signed aggregation and prior-period checks passed.\n')
