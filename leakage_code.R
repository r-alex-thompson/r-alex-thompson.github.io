# Pachijal / Mira: conditional ARR leakage comparisons, revised 3 December 2026.
# Run: Rscript leakage_code.R [input-directory] [output-directory]
# Base R reproduces scenario arithmetic. Optional sf + terra reproduce spatial audit.
# This is an explanatory analysis, not a compliance calculator.
# PDD: https://s3.amazonaws.com/CCBA/Projects/Reforestation_with_Native_Species_in_the_Pachijal_and_Mira_River_Watersheds_for_Carbon_Retention/MCF-VBV--VCS_Project_Description_Template_-_Aug_10%2C_2011.pdf
# Governing versions and sources: https://dendroanalytics.com/draft-leakage-guide.html#arr
args <- commandArgs(trailingOnly = TRUE)
filearg <- grep('^--file=', commandArgs(), value = TRUE)
script_dir <- if (length(filearg)) dirname(normalizePath(sub('^--file=', '', filearg[1]))) else getwd()
input_dir <- if (length(args) >= 1) args[1] else script_dir
output_dir <- if (length(args) >= 2) args[2] else file.path(input_dir, 'pachijal-results')
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
write_result <- function(x, name) write.csv(x, file.path(output_dir, name), row.names = FALSE, na = '')

grazing_area <- 157.5
stocking_proxy <- 1 # head-equivalents/ha, not verified annual beef or milk output
inventory_proxy <- grazing_area * stocking_proxy
capacity_proxy <- 100 + 60 - 14.3 # lower-bound interview arithmetic, not verified mitigation
replacement_yield_proxy <- 1 # compatible equivalent units/ha; not independently measured
biomass_carbon <- 123.11 # tC/ha, inherited regional-reference input, source suitability unverified
tree_carbon <- 100.30 # tC/ha, inherited tree+root input; not broader biomass pools
soc_change <- 0 # deliberately controlled assumption, not an ecological finding
ef <- (biomass_carbon + soc_change) * 44/12
tree_ef <- tree_carbon * 44/12
growth_proxy <- ((5283109/5480500)/(4359000/4921200))^(1/15) - 1
# These two national inventory/pasture endpoints are inherited from the old analysis;
# the original statistical series and commodity-yield transferability remain unverified.
default_growth <- .025
bp5 <- inventory_proxy * (1 + default_growth)^5

market <- function(growth, mitigation = 0) {
  bp <- inventory_proxy * (1 + growth)^5
  area <- max(bp - mitigation, 0) * .75 * .40 / replacement_yield_proxy
  c(baseline = bp, mitigation = mitigation, area = area, carbon = area * ef)
}
iso <- function(nl, mitigation = 0) {
  production <- max(inventory_proxy - mitigation, 0) * (1 + growth_proxy)
  area <- production * .50 * nl / replacement_yield_proxy
  c(baseline = production, mitigation = mitigation, area = area, carbon = area * ef)
}
rows <- list()
add <- function(method, scenario, calculation, timing, status) {
  rows[[length(rows)+1]] <<- data.frame(methodology=method, scenario=scenario,
    production_proxy=unname(calculation['baseline']),
    mitigation_proxy=unname(calculation['mitigation']),
    modeled_or_exposed_ha=unname(calculation['area']),
    illustrative_tco2e=unname(calculation['carbon']), timing=timing, status=status)
}
for (method in c('Verra VMD0054 v1.1','SOCIALCARBON SCD0002 v1.0')) {
 add(method,'2.5% default; no recognized mitigation',market(.025),
     'Cumulative year-five endpoint; do not sum endpoints',
     'Conditional production/carbon inputs; zero SOC assumed; not verified deduction')
 add(method,'2.5% default; 145.7 additional units assumed',market(.025,capacity_proxy),
     'Cumulative year-five land-carbon term; add applicable mitigation emissions',
     'Additional output, attribution agreement and carrying capacity not established')
 add(method,'Legacy 0.5658% stocking-growth proxy',market(growth_proxy),
     'Cumulative year-five endpoint', 'Historical sensitivity; commodity-yield suitability unresolved')
}
add('Isometric Reforestation v1.2','Brazil NL 0.83 sensitivity',iso(.83),
    'First-period market term only',
    'Not an approved Ecuador factor; inherited carbon proxy; eligibility and activity shifting unresolved')
add('Isometric hybrid sensitivity','Proposed-module NL 0.89',iso(.89),
    'Historical hybrid market term only',
    'Different NL definition; not the governing v1.2 equation parameter')
for (capacity in c(capacity_proxy,0,inventory_proxy)) {
 affected <- max(inventory_proxy-capacity,0)
 add('Gold Standard A/R v2.1',paste('Accepted accommodation proxy',capacity),
     c(baseline=inventory_proxy,mitigation=capacity,area=affected,carbon=affected*tree_ef),
     'Upfront potential leakage',
     'All residual animals assumed tree-affecting; capacity and tree-stock suitability unverified')
}
# Reproduced 5-km ESA P95 from supplied crop; overwritten below if spatial files available.
p95 <- 746.98745
add('Equitable Earth M001 v1.2 historical','ESA 5-km P95; displacement fraction 1',
    c(baseline=NA,mitigation=NA,area=grazing_area,carbon=grazing_area*p95),
    'Initial exposure, not observed loss or v1.3 deduction',
    'Analyst-selected geography and substitute data; candidate boundary unresolved')
add('CAR U.S. Forest Protocol v5.1','Geographically ineligible',
    c(baseline=NA,mitigation=NA,area=NA,carbon=NA),
    'Would apply annually to CAR onsite carbon increment', 'No Ecuador deduction calculated')
write_result(do.call(rbind,rows),'pachijal-leakage-scenarios.csv')
write_result(data.frame(displaced_inventory_proxy=inventory_proxy,
 original_screen_requirement=(grazing_area-50)*stocking_proxy,
 indicative_capacity=capacity_proxy,screen_margin=capacity_proxy-(grazing_area-50),
 full_inventory_residual=inventory_proxy-capacity_proxy),'original-screen-reconstruction.csv')
write_result(data.frame(growth_proxy=growth_proxy,default_growth=default_growth,
 biomass_tC_ha=biomass_carbon,tree_tC_ha=tree_carbon,SOC_tC_ha=soc_change,
 hypothetical_AUM_acre=stocking_proxy*1*12/2.47105381,
 CAR_eligible=FALSE),'scenario-inputs.csv')
stopifnot(abs(market(.025)['carbon']-24131.5879766631)<1e-6,
 abs(market(.025,capacity_proxy)['carbon']-4400.7482766631)<1e-6,
 abs(iso(.83)['carbon']-29671.7835524094)<1e-6,
 abs(iso(.89)['carbon']-31816.7317610174)<1e-6,
 abs((inventory_proxy-capacity_proxy)*tree_ef-4339.6466666667)<1e-6)

kml <- file.path(input_dir,'KML_1080_01Nov2011.kml')
tif <- file.path(input_dir,'pachijal_ESA_AGB_2010_100m_crop.tif')
if (file.exists(kml) && file.exists(tif) && requireNamespace('sf',quietly=TRUE) && requireNamespace('terra',quietly=TRUE)) {
  pieces <- list()
  for (layer in sf::st_layers(kml)$name) {
    x <- sf::st_make_valid(sf::st_read(kml,layer=layer,quiet=TRUE))
    x <- x[as.character(sf::st_geometry_type(x)) %in% c('POLYGON','MULTIPOLYGON'),]
    if (!nrow(x)) next
    names <- if ('Name' %in% colnames(x)) as.character(x$Name) else rep('',nrow(x))
    pieces[[length(pieces)+1]] <- sf::st_sf(source_layer=layer,placemark_name=names,
        geometry=sf::st_geometry(sf::st_transform(x,6933)))
  }
  polygons <- sf::st_make_valid(do.call(rbind,pieces))
  labels <- paste(polygons$source_layer,polygons$placemark_name)
  keep <- !grepl('expansion|noeleg|ineligible|\\(#2\\)',labels,ignore.case=TRUE)
  polygons$candidate <- keep
  polygons$area_ha <- as.numeric(sf::st_area(polygons))/10000
  write_result(sf::st_drop_geometry(polygons),'candidate-polygon-audit.csv')
  candidates <- polygons[keep,]
  project <- sf::st_union(sf::st_geometry(candidates))
  candidate_area <- as.numeric(sf::st_area(project))/10000
  write_result(data.frame(pdd_area_ha=383,candidate_area_ha=candidate_area,
        difference_ha=383-candidate_area,status='Label-selected candidates; generic poligono membership unverified'),
        'boundary-reconciliation.csv')
  r <- terra::rast(tif)
  stopifnot(terra::nlyr(r)==1)
  r <- terra::ifel(r>=65535 | r<0,NA,r)
  r <- r*.47*(1+.221)*44/12
  project_utm <- sf::st_make_valid(sf::st_transform(project,32617))
  stats <- list()
  for (km in c(5,10,20)) {
    # Buffer the union, dissolve overlap, and exclude candidate planting geometry.
    belt <- sf::st_difference(sf::st_buffer(project_utm,km*1000),project_utm)
    geometry <- sf::st_sf(geometry=sf::st_transform(belt,terra::crs(r)))
    vals <- terra::extract(r,terra::vect(geometry),touches=TRUE)[[2]]
    vals <- vals[is.finite(vals)]
    q <- as.numeric(quantile(vals,.95,type=7))
    stats[[length(stats)+1]] <- data.frame(buffer_km=km,available_cells=length(vals),
      mean_living_tco2_ha=mean(vals),p95_living_tco2_ha=q,
      initial_exposure_tco2=grazing_area*q,
      status='Exploratory ESA; analyst geography; incomplete boundary and raster coverage not resolved')
  }
  write_result(do.call(rbind,stats),'pachijal-spatial-audit.csv')
} else {
 message('Spatial audit skipped: supply KML/raster and install sf + terra. Scenario arithmetic completed.')
}
message('Results written to ',normalizePath(output_dir))
