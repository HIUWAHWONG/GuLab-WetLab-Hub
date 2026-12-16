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
  for(n in c('site_config.R','data_store.R','ui_helpers.R','auth.R','module_asset.R','module_inventory.R','module_count.R','requisition_phase2.R','order_service.R','comp_table.R','module_requisitions.R','module_stock_link.R','module_erp_flow.R','module_equipment_directory.R','module_funding_projects.R','module_disposal.R','module_reports.R','module_settings.R','module_lookup_lists.R','auth_policy.R','spatial_service.R','comp_grid.R','phase3.R','phase4.R'))sys.source(file.path(app_dir,'R',n),e)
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
  # Requisitions Phase 2: the status list, the new columns (added to old workbooks automatically) and the read-only snapshot must be in place.
  req<-e$ensure_requisition_columns(loaded$Requisitions)
  p2<-c('Original Item Description','Original Supplier Item','Original Quantity','Original Requester','Original Request Date','Split From ID','Merged Group','Stocked Flag','Stock Table','Stock Item ID')
  stopifnot(all(p2%in%names(req)),'Needs Info'%in%e$requisition_statuses,all(c('INV_Cell_Lines','INV_PDX_Models')%in%names(loaded)))
  stopifnot(identical(e$ensure_requisition_columns(req)[,p2],req[,p2]))  # running the upgrade twice changes nothing
  stopifnot(all(c('INV_Cell_Lines','INV_PDX_Models')%in%vapply(e$stock_stockable_definitions(list(a=list(sheet='INV_Cell_Lines'),b=list(sheet='INV_PDX_Models'))),function(d)d$sheet,'')))
  message('PASS: Requisitions Phase 2 schema (snapshot, split, merged group, stock link) is in place and idempotent; Cell Lines / PDX Models can receive stock.')
  # Phase 3: admin-only add, Dymo labels and schema columns. Data columns appear after the updated app has been started once.
  stopifnot(identical(e$inventory_role_key('Super Admin'),'super_admin'),isTRUE(e$inventory_profile_can_add(list(authorized=TRUE,role='Inventory_Manager',permissions=list(`Manage Inventory`=TRUE)))),
    !isTRUE(e$inventory_profile_can_add(list(authorized=TRUE,role='Lab_User',permissions=list(`Manage Inventory`=TRUE)))))
  l<-e$label_lines('Kasumi-1','5','2026-12-16','T1-R2-B3 [C4]','Admin');stopifnot(length(l)==4L,identical(l[2],'P5 | 2026-12-16'))
  p3<-intersect(c(e$p3_verify_columns),names(loaded$INV_Reagents));if(length(p3)==2L)message('PASS: Phase 3 columns (Last Verified Date, Legacy Status) are in place.') else message('NOTE: Phase 3 columns are added the first time the updated app starts.')
  message('PASS: Phase 3 permission rules and label layout are in place.')
  message('ERP connector: ',e$GULAB_ERP_FLOW_VERSION,'. Chromote installed: ',requireNamespace('chromote',quietly=TRUE),'.')
  message('PASS: no data files were changed. COH login/MFA and ERP navigation require a separate live test.')
  invisible(TRUE)
}
if(!identical(getOption('gulab.selftest.autorun'),FALSE))gulab_self_test()
