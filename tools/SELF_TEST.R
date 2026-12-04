# Read-only deployment checks. Run from the app folder: source('SELF_TEST.R', encoding='UTF-8').
gulab_self_test <- function(app_dir=getwd()) {
  app_dir<-normalizePath(app_dir,winslash='/',mustWork=TRUE)
  if(!file.exists(file.path(app_dir,'app.R')))stop('Run this check from the folder containing app.R.')
  version_file<-file.path(app_dir,'VERSION')
  if(!file.exists(version_file)||!grepl('^[0-9]+([.][0-9]+){1,2}$',trimws(readLines(version_file,n=1L,warn=FALSE))))stop('This is not a GuLab application folder (VERSION file missing or invalid).')
  required<-c('shiny','bslib','DT','readxl','openxlsx','dplyr','stringr','lubridate','zip','digest','jsonlite','processx')
  missing<-required[!vapply(required,requireNamespace,logical(1),quietly=TRUE)]
  if(length(missing))stop('Install the required packages first: ',paste(missing,collapse=', '),'. Run install_packages.R.')
  sources<-c('app.R',file.path('R',list.files(file.path(app_dir,'R'),pattern='[.]R$')))
  for(p in sources)invisible(parse(file.path(app_dir,p),encoding='UTF-8'))
  message('PASS: ',length(sources),' R source files parse.')
  e<-new.env(parent=globalenv())
  for(n in c('data_store.R','ui_helpers.R','auth.R','module_asset.R','module_inventory.R','module_count.R','module_requisitions.R','module_erp_flow.R','module_equipment_directory.R','module_funding_projects.R','module_disposal.R','module_reports.R','module_settings.R','module_lookup_lists.R'))sys.source(file.path(app_dir,'R',n),e)
  tree<-parse(file.path(app_dir,'app.R'))
  for(name in c('DATA_FILES','asset_definitions')){
    found<-Filter(function(x)is.call(x)&&identical(x[[1]],as.name('<-'))&&identical(x[[2]],as.name(name)),as.list(tree))
    if(length(found)!=1L)stop('Could not identify ',name)
    eval(found[[1]],e)
  }
  data_root<-Sys.getenv('GULAB_DATA_ROOT',file.path(app_dir,'data'))
  paths<-file.path(data_root,unname(e$DATA_FILES));if(any(!file.exists(paths)))stop('Missing data modules: ',paste(names(e$DATA_FILES)[!file.exists(paths)],collapse=', '),'. Start the updated app once to register new directories.')
  loaded<-lapply(paths,e$read_first_sheet);names(loaded)<-names(e$DATA_FILES)
  pcs<-loaded$INV_PC;needed<-c('Form Factor','Application Date','Configuration Summary','Assigned User','Location')
  stopifnot(all(needed%in%names(pcs)),any(c('Asset Tag','Asset Number')%in%names(pcs)),all(c('INV_PC','REF_Shared_Equipment')%in%names(loaded)),'pc'%in%names(e$asset_definitions))
  for(name in names(loaded)[grepl('^INV_',names(loaded))]){
    d<-loaded[[name]];if('Item ID'%in%names(d)){ids<-trimws(as.character(d[['Item ID']]));ids<-ids[nzchar(ids)];if(anyDuplicated(ids))stop('Duplicate Item IDs in ',name)}
  }
  if(nrow(pcs)&&any(!as.character(pcs[['Form Factor']])%in%c('Laptop','Desktop')))stop('PC Type must be Laptop or Desktop.')
  counters<-loaded$ID_Counters;stopifnot(all(c('Data Module','Prefix','Last Number')%in%names(counters)),'INV_PC'%in%counters[['Data Module']])
  message('PASS: all data modules open; PC schema, categories, stable IDs and counters are present.')
  message('ERP connector: ',e$GULAB_ERP_FLOW_VERSION,'. Chromote installed: ',requireNamespace('chromote',quietly=TRUE),'.')
  message('PASS: no data files were changed. COH login/MFA and ERP navigation require a separate live test.')
  invisible(TRUE)
}
if(!identical(getOption('gulab.selftest.autorun'),FALSE))gulab_self_test()
