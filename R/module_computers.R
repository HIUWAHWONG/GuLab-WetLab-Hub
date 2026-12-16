# Standalone, offline Dell device-name classification. Base R only.
# Returns one FORM_FACTOR and one PERFORMANCE_CLASS, without network access.
classify_dell_device <- function(device_name) {
  if(length(device_name)!=1L)stop('device_name must be a single string.')
  if(is.na(device_name))device_name<-''
  name<-tolower(trimws(as.character(device_name)))
  name<-gsub('[\u2010-\u2015\u2212]','-',name,perl=TRUE)
  has<-function(pattern)grepl(pattern,name,perl=TRUE)
  model<-function(numbers)has(paste0('(?<![a-z0-9])(?:',paste(numbers,collapse='|'),')(?![a-z0-9])'))
  precision<-has('\\bprecision\\b');optiplex<-has('\\boptiplex\\b');latitude<-has('\\blatitude\\b')
  inspiron<-has('\\binspiron\\b');vostro<-has('\\bvostro\\b');xps<-has('\\bxps\\b')
  alienware<-has('\\balienware\\b');gaming_g<-has('\\bg[0-9]{1,2}\\b')
  performance_class<-if(precision)'Workstation'else if(alienware||gaming_g)'High-Performance/Gaming'else'Regular'
  form_factor<-'Unknown'
  aio<-has('\\baio\\b|\\ball[ -]+in[ -]+one\\b')
  desktop<-has('\\btower\\b|\\bdesktop\\b|\\brack\\b')
  laptop<-has('\\blaptop\\b|\\bnotebook\\b|\\b2[ -]+in[ -]+1\\b')
  precision_desktop<-c('7920','5820','3660','3650','7820','7865','5860','7960','3240','3260','3460')
  precision_laptop<-c('3581','5560','7680','7780','5480','5680','7670','7770','3571','5570')
  if(optiplex)form_factor<-if(aio)'Desktop (All-in-One)'else'Desktop'
  else if(latitude)form_factor<-'Laptop'
  else if(precision){
    if(desktop||model(precision_desktop))form_factor<-'Desktop'
    else if(laptop||model(precision_laptop))form_factor<-'Laptop'
    if(aio)form_factor<-'Desktop (All-in-One)'
  }else if(inspiron){
    if(aio)form_factor<-'Desktop (All-in-One)'
    else if(desktop||model(c('3910','3020')))form_factor<-'Desktop'
    else if(laptop||model(c('3511','3520','5410','7420','7620'))||inspiron)form_factor<-'Laptop'
  }else if(vostro){
    if(aio)form_factor<-'Desktop (All-in-One)'
    else if(desktop||model(c('3900','3020','5890')))form_factor<-'Desktop'
    else if(laptop||model(c('3420','3520','5620','7620'))||vostro)form_factor<-'Laptop'
  }else if(xps){
    if(aio)form_factor<-'Desktop (All-in-One)'
    else if(desktop||model(c('8940','8950','8960')))form_factor<-'Desktop'
    else if(laptop||model(c('13','14','15','16','17','9315','9520','9720'))||xps)form_factor<-'Laptop'
  }else if(alienware){
    if(has('\\baurora\\b')||desktop)form_factor<-'Desktop'
    else if(laptop||has('\\b(?:m15|m16|x14|x16|m18)\\b'))form_factor<-'Laptop'
  }else if(gaming_g)form_factor<-'Laptop'
  else if(aio)form_factor<-'Desktop (All-in-One)'
  else if(desktop||has('\\baurora\\b')||model(c('8960','8950','7920','5820','3660')))form_factor<-'Desktop'
  else if(laptop||model(c('3581','5560'))||has('\\b(?:m15|m16|x16|g15|g16)\\b'))form_factor<-'Laptop'
  list(form_factor=form_factor,performance_class=performance_class)
}

# Computers task view 1.1.1. Asset Tag identifies the computer.
pc_directory_types <- c('Laptop','Desktop','Desktop (All-in-One)')
pc_directory_classes <- c('Regular','Workstation','High-Performance/Gaming')
pc_directory_fields <- c('Asset Tag','Form Factor','Class','Assigned User','Location','Connected Instrument','Static IP / MAC','Software Licenses','Host Name','Manufacturer','Model','Configuration Summary','Operating System','PC Status','Application Date','Serial Number','Purchase Date','Warranty End Date','Notes')
pc_directory_data <- function(store){
  d<-get_sheet(store,'INV_PC');before<-d
  for(pair in list(c('Asset Number','Asset Tag'),c('Storage Location','Location'),c('PC Type','Form Factor'))){
    old<-pair[1];new<-pair[2]
    if(old%in%names(d)&&!new%in%names(d))names(d)[names(d)==old]<-new
    else if(all(pair%in%names(d))){blank<-is.na(d[[new]])|!nzchar(trimws(as.character(d[[new]])));d[[new]][blank]<-d[[old]][blank]}
  }
  for(column in unique(c('Item ID',pc_directory_fields,'Updated Time')))if(!column%in%names(d))d[[column]]<-rep('',nrow(d))
  for(i in seq_len(nrow(d))){
    if(tolower(pc_bulk_text(d[['Form Factor']][i]))=='workstation'){if(!nzchar(pc_bulk_text(d[['Class']][i])))d[['Class']][i]<-'Workstation';d[['Form Factor']][i]<-''}
    inferred<-classify_dell_device(paste(pc_bulk_text(d[['Manufacturer']][i]),pc_bulk_text(d[['Model']][i]),pc_bulk_text(d[['Host Name']][i])))
    if(!nzchar(pc_bulk_text(d[['Form Factor']][i]))&&inferred$form_factor!='Unknown')d[['Form Factor']][i]<-inferred$form_factor
    if(!nzchar(pc_bulk_text(d[['Class']][i])))d[['Class']][i]<-inferred$performance_class
  }
  if(!identical(before,d))store$sheets[['INV_PC']]<-d
  d
}
pc_directory_choices <- function(store,column,current=character()){
  values<-switch(column,'Form Factor'=pc_directory_types,'Class'=pc_directory_classes,'Assigned User'=c('Public',user_choice_values(store)),'PC Status'=control_list_values(store,'PC Status'),'Location'=location_choice_values(store),'Operating System'=c(control_list_values(store,'Operating System'),pc_directory_data(store)[['Operating System']]),character())
  values<-unique(c(as.character(values),as.character(current)));values<-values[!is.na(values)&nzchar(trimws(values))]
  with_blank_choice(values)
}
pc_directory_stamp <- function(d,ids){d[['Updated Time']][as.character(d[['Item ID']])%in%ids]<-format(Sys.time(),'%Y-%m-%d %H:%M:%S');d}
pc_directory_stage_file <- function(d,path){
  if(nrow(d))return(write_verified_workflow_file(d,path,'INV_PC'))
  write_module_file(d,path,'INV_PC')
  expected<-module_text_values(d);actual<-module_text_values(read_first_sheet(path))
  if(!identical(names(expected),names(actual))||!identical(dim(expected),dim(actual)))stop('Empty computer workbook verification failed. The original file is unchanged.')
  invisible(path)
}
pc_directory_write <- function(store,d,ids,action,signature){
  if(!has_permission(store,'Manage Inventory'))stop('You have view-only computer access.')
  path<-module_disk_path(store,'INV_PC');lock<-paste0(path,'.saving')
  if(!dir.create(lock,showWarnings=FALSE))stop('Another computer save is in progress. Refresh and retry.')
  on.exit(unlink(lock,recursive=TRUE),add=TRUE);assert_module_current(store,'INV_PC')
  if(!identical(module_file_signature(path),signature))stop('Computers changed after this action was prepared. Refresh and review again.')
  tags<-pc_bulk_key(d[['Asset Tag']]);if(anyDuplicated(tags[nzchar(tags)]))stop('Asset Tag must be unique. No records were saved.')
  d<-pc_directory_stamp(d,ids)
  folder<-file.path(store$backup_root,'computer_changes',paste0(format(Sys.time(),'%Y%m%d_%H%M%S'),'_',sample.int(999999L,1L)));dir.create(folder,recursive=TRUE)
  backup<-file.path(folder,'INV_PC.before.xlsx');before<-unname(tools::md5sum(path))
  if(!file.copy(path,backup)||!identical(unname(tools::md5sum(backup)),before))stop('Backup failed. No computers changed.')
  stage<-tempfile('computer_change_',dirname(path),'.xlsx');on.exit(unlink(stage),add=TRUE)
  pc_directory_stage_file(d,stage)
  if(!identical(unname(tools::md5sum(path)),before))stop('Computers changed during preparation. No files replaced.')
  tryCatch({if(!file.copy(stage,path,overwrite=TRUE)||!identical(unname(tools::md5sum(path)),unname(tools::md5sum(stage))))stop('Could not verify the computer save.')},error=function(e){
    restored<-file.copy(backup,path,overwrite=TRUE)&&identical(unname(tools::md5sum(path)),before)
    stop(conditionMessage(e),if(restored)' Original file restored.'else paste0(' Restore the backup at: ',folder))
  })
  store$sheets[['INV_PC']]<-d;update_module_signature(store,'INV_PC');store$dirty<-FALSE;store$last_saved<-Sys.time()
  fn<-shiny::isolate(store$overview_dirty);if(is.function(fn))fn(TRUE)
  for(id in ids)safe_append_audit_log(store,action,'INV_PC',id,details='Reviewed change in Computers')
  invisible(d)
}
pc_directory_toolbar_ui <- function(id,can_manage=TRUE){ns<-shiny::NS(id);shiny::div(class='asset-toolbar gulab-pc-toolbar',
  shiny::textInput(ns('search'),'Search',width='100%',placeholder='Asset tag, user, model, hostname or configuration'),
  shiny::selectInput(ns('location_filter'),'Location',c('All locations'='__ALL__'),width='100%'),
  shiny::selectInput(ns('pc_status_filter'),'Status',c('All statuses'='__ALL__'),width='100%'))}
pc_directory_ui <- function(id,definition,can_manage=TRUE,show_toolbar=TRUE,can_add=can_manage){ns<-shiny::NS(id);shiny::div(class='gulab-computers-page',
  page_header('Computers','Computer assets, users, configuration and location',shiny::div(class='pc-page-actions operational-actions',
    if(can_add)shiny::tagList(shiny::actionButton(ns('add'),'Add',class='btn-primary-soft'),pc_bulk_button(ns('pc_bulk_open'))),
    shiny::span(class='pc-selection-tools',shiny::actionButton(ns('select_visible'),'Select all',class='btn-light'),shiny::actionButton(ns('select_none'),'Clear',class='btn-light'),
      if(can_manage)shiny::tagList(shiny::actionButton(ns('edit'),'Edit',class='btn-light',disabled=TRUE,title='Edit one checked computer'),shiny::actionButton(ns('delete_selected'),'Delete',class='btn-danger-soft',disabled=TRUE,title='Delete checked computers'))),
    shiny::downloadButton(ns('export_csv'),'Export CSV',class='btn-secondary-soft'),
    shiny::actionButton(ns('clear_search'),'Reset',class='btn-light'),shiny::actionButton(ns('refresh'),'Refresh',class='btn-light'))),
  shiny::div(class='pc-overview-row pc-selectionbar',shiny::uiOutput(ns('metrics')),shiny::uiOutput(ns('selection_summary'))),
  if(show_toolbar)pc_directory_toolbar_ui(id,can_manage),
  shiny::div(class='full-table-panel',DT::DTOutput(ns('table'))))}
pc_directory_callback <- function(d,columns,store,ns,selected=character()){
  id_index<-match('Item ID',columns)-1L
  original<-stats::setNames(lapply(seq_len(nrow(d)),function(i)as.list(d[i,,drop=FALSE])),as.character(d[['Item ID']]))
  configs<-lapply(intersect(c('Form Factor','Class','Assigned User','Location','PC Status','Operating System'),columns),function(column){v<-pc_directory_choices(store,column);list(column=column,index=match(column,columns)-1L,options=lapply(seq_along(v),function(i)list(value=unname(v[i]),label=names(v)[i])))})
  json<-function(x)jsonlite::toJSON(x,auto_unbox=TRUE)
  htmlwidgets::JS(paste0('var pcOriginals=',json(original),',pcConfigs=',json(configs),',pcColumns=',jsonlite::toJSON(columns,auto_unbox=FALSE),',pcIdIndex=',id_index,',pcChosen=new Set(',jsonlite::toJSON(selected,auto_unbox=FALSE),'),pcTableId=',json(ns('table')),',pcCanEdit=',if(has_permission(store,'Manage Inventory'))'true'else'false',';',
    'function pcDirectoryDraw(){table.rows({page:"current"}).every(function(){var ri=this.index(),row=this.data(),id=String(row[pcIdIndex]);$(table.cell(ri,0).node()).empty().append($("<input>").attr({type:"checkbox","aria-label":"Select "+id}).addClass("pc-directory-select").prop("checked",pcChosen.has(id)).data("id",id));});}',
    'window.gulabPCSelections=window.gulabPCSelections||{};window.gulabPCSelections[pcTableId]=function(ids){pcChosen=new Set(Array.isArray(ids)?ids:[ids]);pcDirectoryDraw();};if(!window.gulabPCSelectionHandler){Shiny.addCustomMessageHandler("gulab.pcDirectorySelect",function(m){var f=window.gulabPCSelections[m.id];if(f)f(m.ids);});window.gulabPCSelectionHandler=true;}',
    'table.off(".pcDirectory");table.on("draw.pcDirectory",pcDirectoryDraw);table.on("click.pcDirectory mousedown.pcDirectory dblclick.pcDirectory","input.pc-directory-select",function(e){e.stopPropagation();});table.on("change.pcDirectory","input.pc-directory-select",function(){var id=String($(this).data("id"));if(this.checked)pcChosen.add(id);else pcChosen.delete(id);Shiny.setInputValue(',json(ns('pc_selected')),',{ids:Array.from(pcChosen),nonce:Date.now()},{priority:"event"});});',
    'table.on("dblclick.pcDirectory","tbody td",function(e){var cell=table.cell(this),ix=cell.index();if(!pcCanEdit||!ix||ix.column===0)return;var column=pcColumns[ix.column];if(column==="Item ID"||column==="Updated Time")return;e.stopImmediatePropagation();var row=table.row(ix.row).data(),id=String(row[pcIdIndex]),old=String((pcOriginals[id]||{})[column]||""),td=$(this),html=td.html(),config=pcConfigs.find(function(c){return c.column===column;}),control=config?$("<select>"):$("<input>").attr("type","text"),done=false;',
    'if(td.find("input,select").length)return;if(config){var found=false;config.options.forEach(function(o){control.append($("<option>").val(o.value).text(o.label));if(o.value===old)found=true;});if(!found)control.append($("<option>").val(old).text(old+" (existing)"));}control.val(old).attr("aria-label",column).css({width:"100%",minWidth:"120px"});td.empty().append(control);function cancel(){if(!done){done=true;td.html(html);}}function save(){if(done)return;var value=control.val();done=true;td.html(html);if(value!==old)Shiny.setInputValue(',json(ns('pc_cell_change')),',{record_id:id,column:column,old:old,value:value,nonce:Date.now()},{priority:"event"});}control.on("mousedown click dblclick",function(x){x.stopPropagation();});control.on("keydown",function(x){if(x.key==="Escape")cancel();if(x.key==="Enter")save();});control.on("blur",config?cancel:save);if(config)control.on("change",save);control.trigger("focus");if(config){try{if(control[0].showPicker)control[0].showPicker();}catch(ignore){}}});pcDirectoryDraw();'))
}
pc_directory_server <- function(id,store,definition,active=function()TRUE){shiny::moduleServer(id,function(input,output,session){
  ns<-session$ns;selected<-shiny::reactiveVal(character());refresh<-shiny::reactiveVal(0L);editing<-shiny::reactiveVal(NULL);deleting<-shiny::reactiveVal(NULL)
  authorized<-function(){if(!has_permission(store,'Manage Inventory'))stop('You have view-only computer access.')}
  fail<-function(e)shiny::showNotification(pc_bulk_error_message(e),type='error',duration=9)
  source<-shiny::reactive({shiny::req(isTRUE(active()));refresh();pc_directory_data(store)})
  filtered<-shiny::reactive({d<-source();q<-trimws(input$search %||% '');if(nzchar(q))d<-d[inventory_search_mask(d,q),,drop=FALSE];location<-input$location_filter %||% '__ALL__';status<-input$pc_status_filter %||% '__ALL__';if(location!='__ALL__')d<-d[as.character(d$Location)==location,,drop=FALSE];if(status!='__ALL__')d<-d[as.character(d[['PC Status']])==status,,drop=FALSE];d})
  shiny::observe({shiny::req(isTRUE(active()));shiny::invalidateLater(15000,session);current<-module_file_signature(module_disk_path(store,'INV_PC'));expected<-(store$signatures %||% list())[['INV_PC']];if(!is.null(expected)&&!identical(current,expected)){reload_sheet_from_disk(store,'INV_PC');selected(character());refresh(refresh()+1L)}})
  shiny::observe({d<-source();locations<-location_choice_values(store);old<-shiny::isolate(input$location_filter %||% '__ALL__');if(!old%in%c('__ALL__',locations))old<-'__ALL__';shiny::updateSelectInput(session,'location_filter',choices=c('All locations'='__ALL__',stats::setNames(locations,locations)),selected=old)
    states<-unique(c(control_list_values(store,'PC Status'),as.character(d[['PC Status']])));states<-states[!is.na(states)&nzchar(states)];old<-shiny::isolate(input$pc_status_filter %||% '__ALL__');if(!old%in%c('__ALL__',states))old<-'__ALL__';shiny::updateSelectInput(session,'pc_status_filter',choices=c('All statuses'='__ALL__',stats::setNames(states,states)),selected=old)})
  output$metrics<-shiny::renderUI({d<-source();count<-function(column,values)paste(paste(values,vapply(values,function(value)sum(as.character(d[[column]])==value,na.rm=TRUE),integer(1)),sep=': '),collapse=' · ');shiny::div(class='inventory-search-summary',style='padding:8px 12px;display:flex;gap:16px;flex-wrap:wrap;',shiny::strong(paste('Total records:',nrow(d))),shiny::span(paste('Form Factor —',count('Form Factor',pc_directory_types),'· Unknown:',sum(!as.character(d[['Form Factor']])%in%pc_directory_types))),shiny::span(paste('Class —',count('Class',pc_directory_classes))))})
  shiny::observe({if(!isTRUE(active()))return();n<-length(selected());session$sendCustomMessage('gulab.pcControls',list(controls=list(
    list(id=ns('edit'),enabled=n==1L,label='Edit',title='Edit one checked computer'),
    list(id=ns('delete_selected'),enabled=n>0L,label='Delete',title='Delete checked computers'),
    list(id=ns('select_visible'),enabled=nrow(filtered())>0L,label='Select all'),list(id=ns('select_none'),enabled=n>0L,label='Clear'))))})
  output$selection_summary<-shiny::renderUI(shiny::span(class='task-note',paste(nrow(filtered()),'displayed ·',length(selected()),'checked · Double-click a field to edit.')))
  columns<-c('Asset Tag','Form Factor','Class','Assigned User','Location','Host Name','PC Status','Operating System','Configuration Summary','Manufacturer','Model','Serial Number','Application Date','Purchase Date','Warranty End Date','Updated Time','Notes','Item ID')
  output$table<-DT::renderDT({d<-filtered();display<-data.frame(Select=rep('',nrow(d)),d[,columns,drop=FALSE],check.names=FALSE)
    DT::datatable(display,rownames=FALSE,escape=TRUE,selection='none',editable=FALSE,callback=pc_directory_callback(d,names(display),store,ns,shiny::isolate(selected())),options=list(paging=FALSE,scrollX=TRUE,scrollY='calc(100vh - 330px)',scrollCollapse=TRUE,dom='ti',order=list(),columnDefs=list(list(orderable=FALSE,targets=0L),list(visible=FALSE,targets=match('Item ID',names(display))-1L))),class='stripe hover')},server=FALSE)
  sync<-function(ids){selected(unique(as.character(ids)));session$sendCustomMessage('gulab.pcDirectorySelect',list(id=ns('table'),ids=as.list(selected())))}
  shiny::observeEvent(input$pc_selected,{ids<-as.character(unlist(input$pc_selected$ids));selected(intersect(ids,as.character(source()[['Item ID']])))})
  shiny::observeEvent(input$select_visible,sync(filtered()[['Item ID']]));shiny::observeEvent(input$select_none,sync(character()))
  shiny::observeEvent(input$clear_search,{shiny::updateTextInput(session,'search',value='');shiny::updateSelectInput(session,'location_filter',selected='__ALL__');shiny::updateSelectInput(session,'pc_status_filter',selected='__ALL__');sync(character())})
  shiny::observeEvent(input$refresh,{tryCatch({reload_sheet_from_disk(store,'INV_PC');reload_sheet_from_disk(store,'Locations');reload_sheet_from_disk(store,'ControlTable');refresh(refresh()+1L);sync(character())},error=fail)})
  shiny::observeEvent(input$pc_cell_change,{tryCatch({authorized();e<-input$pc_cell_change;assert_module_current(store,'INV_PC');d<-pc_directory_data(store);i<-which(as.character(d[['Item ID']])==pc_bulk_text(e$record_id));column<-pc_bulk_text(e$column);if(length(i)!=1L||!column%in%pc_directory_fields)stop('That computer or field is no longer available.')
    old<-pc_bulk_text(d[[column]][i]);if(!identical(old,pc_bulk_text(e$old)))stop('This field changed after the list loaded. Refresh before editing.')
    value<-pc_bulk_text(e$value)
    if(column%in%c('Form Factor','Class','Assigned User','Location','PC Status','Operating System')&&!value%in%unname(pc_directory_choices(store,column,old)))stop('Choose a value from the dropdown.')
    if(column%in%c('Application Date','Purchase Date','Warranty End Date'))value<-pc_bulk_date(value)
    if(column=='Asset Tag'&&nzchar(pc_bulk_key(value))&&any(pc_bulk_key(d[['Asset Tag']][-i])==pc_bulk_key(value)))stop('Asset Tag must be unique. This tag belongs to another computer.')
    if(!identical(old,value)){d[[column]][i]<-value;if(column=='Model'&&nzchar(value)){inferred<-classify_dell_device(paste(d[['Manufacturer']][i],value));d[['Class']][i]<-inferred$performance_class;if(inferred$form_factor!='Unknown')d[['Form Factor']][i]<-inferred$form_factor};pc_directory_write(store,d,as.character(d[['Item ID']][i]),paste('Edit',column),module_file_signature(module_disk_path(store,'INV_PC')));saved_notice('Computer updated.');refresh(refresh()+1L)}
  },error=function(e){refresh(refresh()+1L);fail(e)})})
  field_id<-function(column)paste0('pc_form_',match(column,pc_directory_fields))
  open_editor<-function(mode){tryCatch({authorized();if(mode=='add')inventory_require_add(store);d<-pc_directory_data(store);i<-if(mode=='edit')which(as.character(d[['Item ID']])%in%selected())else integer();if(mode=='edit'&&length(i)!=1L)stop('Select one computer to edit.')
    row<-if(mode=='edit')d[i,,drop=FALSE]else{r<-d[rep(NA_integer_,1),,drop=FALSE];r[]<-'';r[['PC Status']]<-'Requested';r}
    editing(list(mode=mode,row=row,signature=module_file_signature(module_disk_path(store,'INV_PC'))))
    make<-function(column){value<-pc_bulk_text(row[[column]]);id<-ns(field_id(column));if(column%in%c('Form Factor','Class','Assigned User','Location','PC Status','Operating System'))shiny::selectizeInput(id,column,pc_directory_choices(store,column,value),selected=value,options=list(create=identical(column,'Operating System')))else if(column%in%c('Configuration Summary','Notes'))shiny::textAreaInput(id,column,value,rows=3)else shiny::textInput(id,column,value)}
    modal<-shiny::modalDialog(title=if(mode=='edit')paste('Edit computer',pc_bulk_text(row[['Asset Tag']]))else'Add computer',size='l',easyClose=FALSE,
      if(mode=='add')pc_bulk_button(ns('pc_bulk_from_add')),
      shiny::fluidRow(lapply(pc_directory_fields,function(column)shiny::column(if(column%in%c('Configuration Summary','Notes','Software Licenses'))6 else 4,make(column)))),
      footer=shiny::tagList(shiny::modalButton('Cancel'),shiny::actionButton(ns('pc_form_save'),'Save computer',class='btn-primary')))
    modal<-htmltools::tagQuery(modal)$find('.modal-body')$addAttrs(style='max-height:calc(100vh - 190px);overflow-y:auto;')$allTags();shiny::showModal(modal)
  },error=fail)}
  shiny::observeEvent(input$add,open_editor('add'));shiny::observeEvent(input$edit,open_editor('edit'));shiny::observeEvent(input$details,open_editor('edit'))
  shiny::observeEvent(input$pc_form_save,{tryCatch({authorized();state<-editing();if(is.null(state))stop('Open a computer form first.');assert_module_current(store,'INV_PC');if(!identical(state$signature,module_file_signature(module_disk_path(store,'INV_PC'))))stop('Computers changed while this form was open. Reopen the form.')
    row<-pc_bulk_empty(1L);for(column in pc_directory_fields)row[[column]]<-pc_bulk_text(input[[field_id(column)]])
    d<-pc_directory_data(store)
    if(state$mode=='edit'&&!identical(pc_bulk_text(row[['Model']]),pc_bulk_text(state$row[['Model']]))&&nzchar(pc_bulk_text(row[['Model']]))){
      inferred<-classify_dell_device(paste(row[['Manufacturer']],row[['Model']]))
      if(identical(pc_bulk_text(row[['Class']]),pc_bulk_text(state$row[['Class']])))row[['Class']]<-inferred$performance_class
      if(identical(pc_bulk_text(row[['Form Factor']]),pc_bulk_text(state$row[['Form Factor']]))&&inferred$form_factor!='Unknown')row[['Form Factor']]<-inferred$form_factor
    }
    if(state$mode=='edit'){
      id<-as.character(state$row[['Item ID']]);i<-which(as.character(d[['Item ID']])==id);if(length(i)!=1L)stop('This computer is no longer available.')
      check<-pc_bulk_plan(row,d[-i,,drop=FALSE],store,allow_similar=TRUE);if(!length(check$ready))stop(check$checks[1])
      for(column in pc_directory_fields)d[[column]][i]<-check$data[[column]][1]
      pc_directory_write(store,d,id,'Edit computer',state$signature)
    }else{
      p<-pc_bulk_plan(row,d,store);if(!identical(p$outcome[1],'Ready'))stop('This asset tag is already recorded or needs review. Use Edit selected or the import/update preview.')
      pc_bulk_commit(store,p,1L,state$signature,'manual Add')
    };editing(NULL);shiny::removeModal();refresh(refresh()+1L);saved_notice('Computer saved.')
  },error=fail)})
  shiny::observeEvent(input$delete_selected,{tryCatch({authorized();d<-pc_directory_data(store);ids<-intersect(selected(),as.character(d[['Item ID']]));if(!length(ids))stop('Select computers to delete first.');deleting(list(ids=ids,signature=module_file_signature(module_disk_path(store,'INV_PC'))));rows<-d[as.character(d[['Item ID']])%in%ids,,drop=FALSE]
    shiny::showModal(shiny::modalDialog(title=paste('Delete',length(ids),'selected computers?'),shiny::p('Review the selected asset tags. A backup is created before deletion.'),shiny::tags$ul(lapply(seq_len(nrow(rows)),function(i)shiny::tags$li(paste(rows[['Asset Tag']][i],rows[['Model']][i],sep=' · ')))),easyClose=FALSE,footer=shiny::tagList(shiny::modalButton('Cancel'),shiny::actionButton(ns('pc_confirm_delete'),'Delete',class='btn-danger'))))
  },error=fail)})
  shiny::observeEvent(input$pc_confirm_delete,{tryCatch({authorized();state<-deleting();if(is.null(state))stop('Select and review the computers to delete first.');d<-pc_directory_data(store);if(!all(state$ids%in%as.character(d[['Item ID']])))stop('The selected computers changed. Review the deletion again.');d<-d[!as.character(d[['Item ID']])%in%state$ids,,drop=FALSE];pc_directory_write(store,d,character(),'Delete computer',state$signature)
    for(id in state$ids)safe_append_audit_log(store,'Delete computer','INV_PC',id,details='Confirmed multi-selection deletion');deleting(NULL);sync(character());shiny::removeModal();refresh(refresh()+1L);saved_notice(paste(length(state$ids),'computers deleted.'))
  },error=fail)})
  output$export_csv<-shiny::downloadHandler(filename=function()paste0('Computers_',Sys.Date(),'.csv'),content=function(path)write.csv(filtered()[,columns,drop=FALSE],path,row.names=FALSE,na=''))
  pc_bulk_server(input,output,session,store,definition,refresh=function(){refresh(refresh()+1L);sync(character())})
})}
