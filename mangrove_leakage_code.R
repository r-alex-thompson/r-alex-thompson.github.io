# Sine-Saloum / Casamance: conditional mangrove leakage comparison.
# Run: Rscript mangrove_leakage_code.R [input-directory] [output-directory]
# Base R reproduces illustrative scenarios. Optional sf + xml2 audit the registry KML.
# This is an explanatory analysis, not a compliance calculator or project revalidation.
args <- commandArgs(trailingOnly=TRUE)
filearg <- grep('^--file=',commandArgs(),value=TRUE)
script_dir <- if(length(filearg)) dirname(normalizePath(sub('^--file=','',filearg[1]))) else getwd()
input_dir <- if(length(args)>=1) args[1] else script_dir
output_dir <- if(length(args)>=2) args[2] else file.path(input_dir,'mangrove-results')
dir.create(output_dir,recursive=TRUE,showWarnings=FALSE)
write_result <- function(x,name) write.csv(x,file.path(output_dir,name),row.names=FALSE,na='')
# All stress-test inputs are invented. The eligible-area denominator alone is from PDD Table 2.
p <- c(production=100,retained=0,growth=0,mitigation=60,mitigation_baseline=40,
       supply=.6,new_land=.25,replacement_yield=2,carbon_factor=500,
       monitored_conversion=5,mitigation_emissions=10,activity_area=50,
       tree_impact_share=.2,tree_carbon_factor=200,eligible_area=7019.54,
       historic_intensity=.2,mitigation_intensity=.3)
stopifnot(all(is.finite(p)),p['replacement_yield']>0,p['eligible_area']>0)
iso <- function(mitigation,observed=p['monitored_conversion']) {
 stopifnot(mitigation>=0,mitigation<=p['production'],observed>=0)
 u <- p['production']-mitigation
 adjusted <- u*(1+p['growth'])
 cap <- adjusted/p['replacement_yield']
 land <- cap*p['supply']*p['new_land']
 market <- land*p['carbon_factor']
 # Positive-cap single-commodity branch only; zero cap with observed loss is unresolved.
 activity <- if(cap==0 && observed>0) NA_real_ else min(observed,cap)*p['carbon_factor']
 adjustment <- if(is.na(activity)) NA_real_ else max(activity-market,0)
 setNames(unname(c(adjusted,land,market,adjustment,market+adjustment+p['mitigation_emissions'])),c('production','land','market','adjustment','total'))
}
draft <- function(additional) {
 bp <- p['production']*(1+p['growth'])
 fp <- bp-p['retained']
 obp <- p['mitigation_baseline']*(1+p['growth'])
 omp <- obp+additional
 lm <- omp-obp
 setNames(unname(c(bp,fp,obp,omp,lm,fp-lm,as.numeric(fp-lm<=0),if(fp-lm<=0) fp*(p['mitigation_intensity']-p['historic_intensity']) else NA_real_)),c('baseline','foregone','mitigation_baseline','observed','additional','deficit','passes','production_emissions'))
}
gs <- p['activity_area']*p['tree_impact_share']*p['tree_carbon_factor']
rows <- list()
add <- function(method,scenario,amount,timing,status){rows[[length(rows)+1]]<<-data.frame(
 methodology=method,scenario=scenario,illustrative_tco2e=unname(amount),timing=timing,status=status)}
add('AR-AM0014 v3.0','Documented original project assessment',0,'Annual leakage in PDD forecast','PDD and validation conclusion; not new ex-post measurement')
add('VM0033 v2.1','Land-use and ecological safeguards assumed satisfied',0,'Conditional net-benefit accounting','Conditional alternative-method result; eligibility not independently established')
add('VM0033 v2.1','Safeguards not demonstrated',NA,'Not calculated','No residual deduction route supplied by this case study')
add('VM0033 v3.0 / VMD00LK DRAFT','100 foregone, 60 additional',NA,'Annual test for applicable assessment years','Fails full replacement; not zero leakage')
add('VM0033 v3.0 / VMD00LK DRAFT','100 foregone, 100 additional',draft(100)['production_emissions'],'Annual project emissions, not separate leakage charge','Illustrative positive intensity difference; other eligibility assumed')
for(m in c(0,60)){
 z<-iso(m)
 add('Isometric Mangrove v1.1',paste(m,'mitigation; commercial-use scenario'),z['total'],'Combined components have different charging periods','Illustrative commercial branch; eligibility and attribution assumed')
}
add('Isometric Mangrove v1.1','Unmitigated subsistence production',NA,'Eligibility test','Ineligible scenario; no numerical deduction assigned')
add('Gold Standard Mangroves v1.0','50 ha, 20% affected-tree share, 200 tCO2/ha',gs,'Initial project leakage; allocation in first year','Illustrative tree component only; separate ecological assessment required')
add('Gold Standard Mangroves v1.0','No displaced activity affecting trees',0,'Initial tree-leakage component','Conditional tree component; not proof of zero ecological effects')
write_result(do.call(rbind,rows),'mangrove-leakage-scenarios.csv')
write_result(data.frame(parameter=names(p),value=unname(p),evidence=ifelse(names(p)=='eligible_area','PDD v9.3 Table 2; illustrative GS denominator only','Invented sensitivity input; not project observation or method default')),'mangrove-scenario-inputs.csv')
mit <- seq(0,100,by=5)
sens <- do.call(rbind,lapply(mit,function(m){z<-iso(m);d<-draft(m);data.frame(mitigation_tonnes_per_year=m,market_tco2=unname(z['market']),activity_adjustment_tco2=unname(z['adjustment']),combined_tco2e=unname(z['total']),draft_deficit_tonnes_per_year=unname(d['deficit']),draft_full_replacement=as.logical(d['passes']))}))
write_result(sens,'mangrove-mitigation-sensitivity.csv')
stopifnot(abs(iso(60)['market']-1500)<1e-8,abs(iso(60)['adjustment']-1000)<1e-8,
 abs(iso(60)['total']-2510)<1e-8,abs(iso(0)['total']-3760)<1e-8,
 draft(60)['passes']==0,draft(100)['passes']==1,abs(draft(100)['production_emissions']-10)<1e-8,
 abs(gs-2000)<1e-8,is.na(iso(100)['total']))
# Optional spatial audit. Download document 110200000351243 from Verra project 2834,
# save as mangrove-project-boundary.kml in input_dir. Preserve its full original geometry.
kml <- file.path(input_dir,'mangrove-project-boundary.kml')
if(file.exists(kml) && requireNamespace('sf',quietly=TRUE) && requireNamespace('xml2',quietly=TRUE)){
 x<-sf::st_read(kml,quiet=TRUE)
 doc<-xml2::read_xml(kml);xml2::xml_ns_strip(doc)
 pm<-xml2::xml_find_all(doc,'.//Placemark')
 labels<-xml2::xml_text(xml2::xml_find_first(pm,'.//SimpleData[@name="PA_or_Buffer"]'))
 stored<-as.numeric(xml2::xml_text(xml2::xml_find_first(pm,'.//SimpleData[@name="Area_Ha"]')))
 stopifnot(length(labels)==nrow(x))
 y<-sf::st_make_valid(sf::st_transform(x,32628)) # WGS84 UTM 28N, Senegal
 areas<-as.numeric(sf::st_area(y))/1e4
 out<-data.frame(feature_index=seq_len(nrow(x)),boundary_role=labels,stored_attribute_ha=stored,
                recomputed_geometry_ha=areas,crs='EPSG:32628; geometry repaired')
 write_result(out,'mangrove-spatial-audit.csv')
 pa<-sf::st_union(y[labels=='PA',])
 message('Dissolved project geometry ha: ',as.numeric(sf::st_area(pa))/1e4)
}else message('Spatial audit skipped: supply registry KML and install sf/xml2 to rerun; scenario results complete.')
message('Scenario assertions passed. Results written to ',output_dir)
