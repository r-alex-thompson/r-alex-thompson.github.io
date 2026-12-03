# Independent educational calculations, not a registry-approved calculator.
# Usage: Rscript ifm_leakage_code.R [input-directory] [output-directory]
# All scenario inputs are hypothetical. The historical result is separately labelled.
args <- commandArgs(trailingOnly=TRUE)
input <- if(length(args)) args[1] else "."
output <- if(length(args)>1) args[2] else file.path(input,"ifm-results")
dir.create(output,recursive=TRUE,showWarnings=FALSE)
p <- read.csv(file.path(input,"ifm-scenario-inputs.csv"),stringsAsFactors=FALSE)
stopifnot(!anyDuplicated(p$parameter), all(is.finite(p$value)))
x <- setNames(p$value,p$parameter)
vm_factor <- function(permanent, project_ratio, national_ratio) {
 if(!permanent) return(.10)
 if(project_ratio<=0 || national_ratio<0) return(NA_real_)
 r <- national_ratio/project_ratio
 if(r<.85) .70 else if(r<=1.15) .40 else .20
}
vm_deduction <- function(area,baseline,project,factor) {
 stopifnot(area>=0,baseline>=0,project>=0)
 area*max(baseline-project,0)*factor
}
acr_factor <- function(decline,qualifying_small_owners) {
 # Exact boundaries are deliberately unresolved rather than assigned a default.
 if(abs(decline-.05)<1e-10 || abs(decline-.25)<1e-10) return(NA_real_)
 if(decline<.05) 0 else if(decline<.25) .10 else if(qualifying_small_owners) .20 else .30
}
weighted <- function(value,weight) {
 stopifnot(length(value)==length(weight),all(weight>=0),sum(weight)>0)
 sum(value*weight)/sum(weight)
}
car_ledger <- function(actual,baseline) {
 stopifnot(length(actual)==length(baseline),all(actual>=0),all(baseline>=0))
 # Eq 6.13 plus the p77 footnote: retain uncredited positive carryover.
 # With a constant 20% factor, the full balance is 20% of cumulative harvest
 # difference. Only its non-positive part enters cumulative credited effects.
 difference <- cumsum(actual-baseline)
 balance <- .20*difference
 credited <- pmin(balance,0)
 data.frame(year=seq_along(actual),baseline_tCO2e=baseline,actual_tCO2e=actual,
   cumulative_harvest_difference=difference,full_balance=balance,
   annual_signed_adjustment=diff(c(0,credited)),
   cumulative_signed_adjustment=credited,uncredited_carryover=pmax(balance,0))
}
lf <- vm_factor(as.logical(x['permanent']),x['project_stock_ratio'],x['national_stock_ratio'])
vm <- vm_deduction(x['area'],x['baseline_harvest'],x['project_harvest'],lf)
decline <- 1-x['project_output']/x['baseline_output']
acr <- acr_factor(decline,as.logical(x['qualifying_small_owners']))
m0404 <- weighted(x[c('factor_one','factor_two')],x[c('volume_one','volume_two')])
r0 <- weighted(x[c('rate_one_start','rate_two_start')],x[c('basal_area_one','basal_area_two')])
r10 <- weighted(x[c('rate_one_end','rate_two_end')],x[c('basal_area_one','basal_area_two')])
stopifnot(x['interpolation_year']>=0,x['interpolation_year']<=10)
iso <- max(.10,r0+x['interpolation_year']/10*(r10-r0))
results <- data.frame(
 pathway=c('VM0045 v1.2','M0404 proposed factor only','ACR v2.1 default','Isometric Deferred Harvest','Isometric Logged to Protected printed base'),
 rate=c(lf,m0404,acr,iso,iso),
 accounting_base_tCO2e=c(x['area']*max(x['baseline_harvest']-x['project_harvest'],0),NA,x['carbon_benefit'],x['stored']-x['counterfactual'],x['stored']),
 positive_deduction_tCO2e=c(vm,NA,acr*x['carbon_benefit'],iso*(x['stored']-x['counterfactual']),iso*x['stored']),
 status=c('Conditional hypothetical calculation','Draft; parent accounting base not supplied','Conditional; ownership and activity-shifting eligibility not established','Conditional; schedule and eligibility invented','Conditional; differing published base requires applicability resolution'))
h <- read.csv(file.path(input,'ifm-harvest-inputs.csv'))
ledger <- car_ledger(h$actual_tCO2e,h$baseline_tCO2e)
historical <- data.frame(year=c(2021,2022),reported_signed_leakage_tCO2e=c(-661.5,-1119.4),reported_factor=.10,
 source='VCS3996 monitoring report 24 October 2025 p90',status='Reported project result; rounded inputs; not an inventory-level reproduction')
write.csv(results,file.path(output,'ifm-leakage-scenarios.csv'),row.names=FALSE,na='NA')
write.csv(ledger,file.path(output,'ifm-car-ledger.csv'),row.names=FALSE)
write.csv(historical,file.path(output,'ifm-documented-leakage.csv'),row.names=FALSE)
# Direction, boundaries, carryover, recoupment and weighting checks.
stopifnot(vm_deduction(100,5,2,.4)==120, vm_deduction(100,2,5,.4)==0)
stopifnot(vm_factor(TRUE,.5,.4)==.7,vm_factor(TRUE,.5,.5)==.4,vm_factor(TRUE,.5,.6)==.2)
stopifnot(is.na(acr_factor(.05,TRUE)),is.na(acr_factor(.25,TRUE)),acr_factor(.3,TRUE)==.2,acr_factor(.3,FALSE)==.3)
stopifnot(isTRUE(all.equal(ledger$annual_signed_adjustment,c(-8,4,4,0,-10))))
stopifnot(all(ledger$cumulative_signed_adjustment<=0),ledger$uncredited_carryover[3]==4)
stopifnot(isTRUE(all.equal(sum(historical$reported_signed_leakage_tCO2e),-1780.9)))
stopifnot(abs(m0404-.32)<1e-12,abs(iso-.20)<1e-12)
cat('IFM conditional calculations and accounting checks passed.\n')
