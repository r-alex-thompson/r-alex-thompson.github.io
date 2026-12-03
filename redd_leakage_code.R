# Independent conditional examples; no full project baseline or certificate reproduction.
# Usage: Rscript redd_leakage_code.R [input-directory] [output-directory]
args <- commandArgs(trailingOnly=TRUE)
input <- if(length(args)) args[1] else '.'
output <- if(length(args)>1) args[2] else file.path(input,'redd-results')
dir.create(output,recursive=TRUE,showWarnings=FALSE)
p <- read.csv(file.path(input,'redd-scenario-inputs.csv'),stringsAsFactors=FALSE)
stopifnot(!anyDuplicated(p$parameter),all(is.finite(p$value)))
x <- setNames(p$value,p$parameter)
verra <- function(avoided,area,migrant,outside_factor,belt_monitored,belt_baseline,other,market,mitigation) {
 stopifnot(migrant>=0,migrant<=1,area>=0,outside_factor>=0,other>=0,market>=0,mitigation>=0)
 # Assumes outside-belt available-area exhaustion rule is NOT triggered.
 belt <- max(belt_monitored-belt_baseline,0)+other
 outside <- area*migrant*outside_factor
 leakage <- belt+outside+market+mitigation
 c(belt=belt,outside=outside,total=leakage,net=max(avoided-leakage,0))
}
ee <- function(avoided,implementation) {
 # Negative avoided-emissions edge unresolved; never invent a beneficial deduction.
 if(avoided<0) return(c(leakage=NA_real_,net=NA_real_))
 c(leakage=.10*avoided,net=.90*avoided-implementation)
}
iso <- function(avoided,extraction,conversion,s,yield,direct,response,extraction_mitigation,emissions) {
 stopifnot(s>0,s<1,extraction>=0,conversion>=0,extraction+conversion>0,yield>0,direct>=0,response>=0,response<=1,extraction_mitigation>=0,extraction_mitigation<=1)
 # Equal carbon per hectare is required for these area-derived carbon shares.
 aext <- extraction/(extraction+conversion); aconv <- 1-aext
 equivalent <- conversion/(1-s); foregone <- equivalent*yield
 mitigation <- direct+response*max(foregone-direct,0)
 mconv <- min(mitigation/foregone,1)
 rate <- aext*(1-extraction_mitigation)+aconv*(1-mconv)
 leakage <- rate*max(avoided,0)
 c(conversion_equivalent=equivalent,foregone=foregone,mitigation=mitigation,rate=rate,leakage=leakage,net=avoided-leakage-emissions)
}
v <- verra(x['avoided_emissions'],x['avoided_area'],x['migrant_fraction'],x['outside_factor'],x['belt_monitored_carbon'],x['belt_baseline_carbon'],x['belt_other_excess'],x['wood_market'],x['implementation_emissions'])
e <- ee(x['avoided_emissions'],x['implementation_emissions'])
runiso <- function(direct) iso(x['avoided_emissions'],x['extraction_loss_hectares'],x['conversion_loss_hectares'],x['extraction_share'],x['conversion_yield'],direct,x['conversion_system_response'],x['extraction_mitigation_fraction'],x['implementation_emissions'])
i <- runiso(x['conversion_direct_mitigation'])
results <- data.frame(pathway=c('VM0048/VMD0055 conditional','Equitable Earth M002 conditional','Isometric ADD consultation draft conditional'),leakage_tCO2e=c(unname(v[3]),unname(e[1]),unname(i[5])),balance_before_other_deductions_tCO2e=c(unname(v[4]),unname(e[2]),unname(i[6])),boundary=c('Includes30 mitigation emissions within leakage','Implementation30 deducted separately','Implementation30 deducted separately; no joint uncertainty simulation'))
write.csv(results,file.path(output,'redd-leakage-scenarios.csv'),row.names=FALSE,na='NA')
sensitivity <- do.call(rbind,lapply(seq(0,250,10),function(d){a<-runiso(d);data.frame(direct_mitigation_tonnes_year=d,foregone_tonnes_year=unname(a[2]),mitigation_tonnes_year=unname(a[3]),retained_rate=unname(a[4]),leakage_tCO2e=unname(a[5]),net_before_uncertainty=unname(a[6]))}))
write.csv(sensitivity,file.path(output,'redd-mitigation-sensitivity.csv'),row.names=FALSE)
documented <- data.frame(item=c('Draft baseline annual area','Draft effectiveness','Draft migrant fraction','Reconstructed outside-belt area','Reported outside-belt emissions'),value=c(96.58,.9,.07,96.58*.9*.07,2499.70),unit=c('ha/year','fraction','fraction','ha/year','tCO2e/year'),status=c(rep('Draft project-description input; not verified',3),'Reconstructed from displayed draft inputs','Reported only; underlying allocated factor not independently verified'))
write.csv(documented,file.path(output,'redd-documented-inputs.csv'),row.names=FALSE)
stopifnot(abs(96.58*.9*.07-6.08454)<1e-10)
stopifnot(abs(v[3]-3750)<1e-8,abs(v[4]-6250)<1e-8,e[1]==1000,e[2]==8970,abs(i[5]-3500)<1e-8,abs(i[6]-6470)<1e-8)
stopifnot(is.na(ee(-10,0)[1]))
stopifnot(verra(100,0,0,0,0,10,0,0,0)[1]==0,verra(100,100,1,100,0,0,0,0,0)[4]==0)
stopifnot(abs(runiso(200)[5]-500)<1e-8,abs(runiso(250)[5]-500)<1e-8)
stopifnot(all(diff(sensitivity$leakage_tCO2e)<=1e-8))
cat('REDD conditional calculations, mitigation cap and boundary checks passed.\n')
