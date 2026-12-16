# GuLab Computers paste/TXT batch import 1.1.2
GULAB_PC_BULK_VERSION <- '1.1.2'
pc_bulk_columns <- c('Item Name','Form Factor','Class','Application Date','Configuration Summary','Asset Tag','Assigned User','Location','Connected Instrument','Static IP / MAC','Software Licenses','PC Status','Manufacturer','Model','Serial Number','Host Name','Operating System','Purchase Date','Warranty End Date','Stock Quantity','Unit','Notes')
pc_bulk_text <- function(x){if(is.null(x)||!length(x)||is.na(x[1]))''else trimws(as.character(x[1]))}
pc_bulk_key <- function(x){x<-tolower(trimws(as.character(x)));x[is.na(x)]<-'';x[x%in%c('n/a','na','none','unknown','not available','not specified','0','to be filled by o.e.m.')]<-'';x}
pc_bulk_field <- function(x){
  key<-tolower(gsub('[[:space:]_.()/#-]+','',trimws(x)))
  aliases<-list(
    'Item Name'=c('itemname','computername','devicename','name','电脑名称','计算机名称','名称'),
    'Form Factor'=c('formfactor','physicalform','physicaltype','物理形态','pctype','computertype','devicetype','type','类型','电脑类型'),
    'Class'=c('class','deviceclass','computerclass','performanceclass','算力级别','定位级别'),
    'Application Date'=c('applicationdate','requestdate','requesteddate','申请日期','申请时间'),
    'Configuration Summary'=c('configurationsummary','configuration','config','specs','specification','cpu','processor','ram','ramgb','memory','memorygb','storage','storagegb','disk','systemtype','配置','大概配置','处理器','内存','安装的ram','机带ram','硬盘'),
    'Asset Tag'=c('assettag','assetnumber','assetno','资产编号','资产标签','资产号'),
    'Assigned User'=c('assigneduser','assignee','user','username','使用人','使用者','分配用户'),
    'Location'=c('location','storagelocation','room','位置','地点','存放位置'),
    'PC Status'=c('pcstatus','status','状态','电脑状态'),
    'Manufacturer'=c('manufacturer','systemmanufacturer','vendor','品牌','制造商'),
    'Model'=c('model','systemmodel','型号'),
    'Serial Number'=c('serialnumber','serial','sn','servicetag','序列号','服务编号'),
    'Host Name'=c('hostname','systemname','主机名'),
    'Operating System'=c('operatingsystem','os','osname','操作系统'),
    'Purchase Date'=c('purchasedate','购买日期'),
    'Warranty End Date'=c('warrantyenddate','warrantyexpiration','保修到期日'),
    'Stock Quantity'=c('stockquantity','quantity','qty','数量'),
    'Unit'=c('unit','uom','单位'),
    'Notes'=c('notes','note','comments','备注'))
  hit<-names(aliases)[vapply(aliases,function(v)key%in%v,logical(1))]
  if(length(hit))hit[1L]else''
}
pc_bulk_empty <- function(n=0L){as.data.frame(stats::setNames(lapply(pc_bulk_columns,function(x)rep('',n)),pc_bulk_columns),check.names=FALSE,stringsAsFactors=FALSE)}
pc_bulk_parse <- function(text,limit=500L){
  if(nchar(text,type='bytes')>2*1024^2)stop('The pasted text is larger than 2 MB. Split it into smaller batches.')
  text<-sub('^\ufeff','',gsub('\r\n?','\n',as.character(text)));lines<-strsplit(text,'\n',fixed=TRUE)[[1L]]
  nonempty<-which(nzchar(trimws(lines)))
  if(!length(nonempty))stop('Paste computer information or choose a TXT file first.')
  first<-trimws(lines[nonempty[1L]]);warnings<-character();rows<-list()
  delimiter<-if(grepl('\t',first))'\t'else if(grepl('|',first,fixed=TRUE))'|'else if(grepl(',',first,fixed=TRUE))','else''
  if(nzchar(delimiter)){
    tab_lines<-lines[nzchar(trimws(lines))]
    if(delimiter=='|'){
      tab_lines<-gsub('^\\s*\\||\\|\\s*$','',tab_lines,perl=TRUE)
      tab_lines<-tab_lines[!grepl('^[[:space:]|:-]+$',tab_lines)]
    }
    header<-tryCatch(utils::read.table(text=tab_lines[1L],sep=delimiter,header=FALSE,quote='"',comment.char='',colClasses='character',fill=TRUE,check.names=FALSE),error=function(e)NULL)
    mapping<-if(!is.null(header))vapply(as.character(header[1,]),pc_bulk_field,character(1))else character()
    if(sum(nzchar(mapping))>=2L){
      table<-tryCatch(utils::read.table(text=paste(tab_lines,collapse='\n'),sep=delimiter,header=FALSE,quote='"',comment.char='',colClasses='character',fill=TRUE,blank.lines.skip=TRUE,check.names=FALSE,strip.white=FALSE,na.strings=NULL),error=function(e)stop('Could not read the table: ',conditionMessage(e)))
      if(nrow(table)<2L)stop('The table has a header but no computer rows.')
      if(ncol(table)>length(mapping))stop('A table row has more values than its header. Use tabs or quote values containing commas.')
      repeated<-names(which(table(mapping[nzchar(mapping)&mapping!='Configuration Summary'])>1L))
      if(length(repeated))stop('More than one column maps to ',paste(repeated,collapse=', '),'. Keep one column for each field.')
      if(nrow(table)-1L>limit)stop('A batch can contain up to ',limit,' computers.')
      unknown<-as.character(table[1,!nzchar(mapping),drop=TRUE]);if(length(unknown))warnings<-c(warnings,paste('Unmapped columns:',paste(unknown,collapse=', ')))
      for(i in 2:nrow(table)){
        row<-pc_bulk_empty(1L)
        for(j in which(nzchar(mapping))){v<-pc_bulk_text(table[[j]][i]);if(nzchar(v)){
          if(mapping[j]=='Configuration Summary'&&!tolower(gsub('[[:space:]]+','',as.character(table[[j]][1L])))%in%c('configuration','config','specs','configurationsummary','配置','大概配置'))v<-paste0(trimws(as.character(table[[j]][1L])),': ',v)
          row[[mapping[j]]]<-paste(c(pc_bulk_text(row[[mapping[j]]]),v)[nzchar(c(pc_bulk_text(row[[mapping[j]]]),v))],collapse='; ')
        }}
        if(any(nzchar(as.character(row[1,]))))rows[[length(rows)+1L]]<-row
      }
    }
  }
  if(!length(rows)){
    current<-pc_bulk_empty(1L);seen<-character();last<-'';unmapped<-character()
    flush<-function(){if(any(nzchar(as.character(current[1,])))){rows[[length(rows)+1L]]<<-current;current<<-pc_bulk_empty(1L);seen<<-character();last<<-''}}
    for(line in lines){
      # Empty lines separate hardware sections in reports; they are not records.
      if(!nzchar(trimws(line)))next
      if(grepl('^\\s*[-=]{3,}\\s*$',line,perl=TRUE)||grepl('^\\s*(Computer|PC|Device|电脑|计算机)\\s*#?[0-9]+\\s*[:：]?\\s*$',line,perl=TRUE,ignore.case=TRUE)){flush();next}
      match<-regexec('^\\s*([^:：=\\t]{1,70})\\s*[:：=\\t]\\s*(.*)$',line,perl=TRUE);parts<-regmatches(line,match)[[1L]]
      field<-if(length(parts))pc_bulk_field(parts[2L])else''
      if(nzchar(field)){
        value<-parts[3L]
        if(field%in%seen&&field!='Configuration Summary')flush()
        if(field=='Configuration Summary'&&!tolower(gsub('[[:space:]]+','',parts[2L]))%in%c('configuration','config','specs','configurationsummary','配置','大概配置'))value<-paste0(trimws(parts[2L]),': ',value)
        current[[field]]<-paste(c(pc_bulk_text(current[[field]]),value)[nzchar(c(pc_bulk_text(current[[field]]),value))],collapse='; ');seen<-c(seen,field);last<-field
      }else if(nzchar(last)&&last%in%c('Configuration Summary','Notes'))current[[last]]<-paste(current[[last]],trimws(line),sep='\n')
      else unmapped<-c(unmapped,trimws(line))
      if(length(rows)>limit)stop('A batch can contain up to ',limit,' computers.')
    }
    flush();if(length(unmapped))warnings<-c(warnings,paste(length(unmapped),'unmapped text line(s); check the preview.'))
  }
  if(!length(rows))stop('No computer fields were recognized. Use a table with headers or Field: Value lines.')
  if(length(rows)>limit)stop('A batch can contain up to ',limit,' computers.')
  out<-do.call(rbind,rows);rownames(out)<-NULL
  list(data=out,warnings=unique(warnings))
}
pc_bulk_read_file <- function(path){
  size<-file.info(path)$size;if(is.na(size)||size>2*1024^2)stop('Each TXT file must be smaller than 2 MB.')
  raw<-readBin(path,'raw',size)
  if(length(raw)>=2L&&identical(raw[1:2],as.raw(c(255,254)))||length(raw)>=2L&&identical(raw[1:2],as.raw(c(254,255)))){
    encoding<-if(identical(raw[1:2],as.raw(c(255,254))))'UTF-16LE'else'UTF-16BE';con<-file(path,open='rt',encoding=encoding);on.exit(close(con),add=TRUE)
    return(sub('^\ufeff','',paste(readLines(con,warn=FALSE),collapse='\n')))
  }
  if(any(raw==as.raw(0)))stop('This file contains binary data. Save it as UTF-8 TXT and try again.')
  text<-rawToChar(raw);utf8<-iconv(text,from='UTF-8',to='UTF-8',sub=NA_character_)
  if(is.na(utf8))utf8<-iconv(text,from='GB18030',to='UTF-8',sub=NA_character_)
  if(is.na(utf8))stop('Could not decode this TXT file. Save it as UTF-8 and try again.')
  sub('^\ufeff','',utf8)
}
pc_bulk_filename_user <- function(name){
  name<-pc_bulk_text(name);if(!nzchar(name))return('')
  name<-basename(gsub('\\','/',name,fixed=TRUE))
  stem<-tools::file_path_sans_ext(name);stem<-sub('\\s*\\([0-9]+\\)$','',stem,perl=TRUE)
  if(!grepl('^PC_Info_',stem,ignore.case=TRUE))return('')
  account<-sub('^PC_Info_','',stem,ignore.case=TRUE)
  tolower(trimws(sub('_.*$','',account)))
}
pc_bulk_parse_file <- function(path,name,users){
  parsed<-pc_bulk_parse(pc_bulk_read_file(path));parsed$data$.source_file<-basename(name)
  account<-pc_bulk_filename_user(name)
  if(nzchar(account)){
    people<-inventory_user_directory(users);match<-unique(people$name[tolower(people$id)==account])
    if(account=='public')match<-'Public'
    if(length(match)==1L){
      missing<-is.na(parsed$data[['Assigned User']])|!nzchar(trimws(parsed$data[['Assigned User']]))
      parsed$data[['Assigned User']][missing]<-match
      if(any(missing))parsed$warnings<-c(parsed$warnings,paste0(basename(name),': ',sum(missing),' user value(s) matched from PC_Info_',account,' -> ',match,'.'))
    }else parsed$warnings<-c(parsed$warnings,paste0(basename(name),': account "',account,'" after PC_Info_ was not a unique system-user match. Choose Assigned User in the preview.'))
  }else parsed$warnings<-c(parsed$warnings,paste0(basename(name),': use PC_Info_USERID.txt (optional suffix: _1 or _label); missing users stay blank.'))
  parsed
}
pc_bulk_error_message <- function(e,fallback='Could not prepare the preview. Check the file report and try again.'){
  message<-tryCatch(pc_bulk_text(conditionMessage(e)),error=function(x)'')
  if(nzchar(message))message else fallback
}
pc_bulk_read_files <- function(files,users,progress=function(value,detail){}){
  required<-c('name','datapath')
  if(!is.data.frame(files)||!nrow(files)||!all(required%in%names(files)))stop('Choose TXT files before preparing the preview.')
  sizes<-file.info(as.character(files$datapath))$size
  if(sum(sizes[!is.na(sizes)])>4*1024^2)stop('Selected files exceed 4 MB. Split them into smaller batches.')
  parsed<-list();warnings<-character();report<-vector('list',nrow(files))
  for(i in seq_len(nrow(files))){
    name<-basename(as.character(files$name[i]));progress((i-1)/nrow(files),paste('Reading',i,'of',nrow(files),':',name))
    result<-tryCatch(pc_bulk_parse_file(as.character(files$datapath[i]),name,users),error=function(e)e)
    if(inherits(result,'condition')){
      report[[i]]<-data.frame(File=name,Computers=0L,Result='Failed',Message=pc_bulk_error_message(result),check.names=FALSE)
    }else{
      parsed[[length(parsed)+1L]]<-result$data;warnings<-c(warnings,result$warnings)
      report[[i]]<-data.frame(File=name,Computers=nrow(result$data),Result='Read',Message=paste(result$warnings,collapse=' '),check.names=FALSE)
    }
  }
  progress(1,'File preview ready')
  data<-if(length(parsed))do.call(rbind,parsed)else pc_bulk_empty()
  if(!'.source_file'%in%names(data))data$.source_file<-character(nrow(data))
  if(nrow(data)>500L)stop('The selected files contain more than 500 computers. Split them into smaller batches.')
  rownames(data)<-NULL
  list(data=data,warnings=unique(warnings),files=do.call(rbind,report))
}
pc_bulk_date <- function(x){
  x<-pc_bulk_text(x);if(!nzchar(x))return('')
  for(fmt in c('%Y-%m-%d','%m/%d/%Y','%Y/%m/%d')){d<-suppressWarnings(as.Date(x,format=fmt));if(!is.na(d)&&identical(format(d,fmt),x))return(as.character(d))}
  stop('Use YYYY-MM-DD or MM/DD/YYYY for dates.')
}
pc_bulk_choices <- function(store,column){
  v<-if(column=='Assigned User')c('Public',user_choice_values(store))else if(column=='PC Status')control_list_values(store,'PC Status')else if(column=='Location')location_choice_values(store)else if(column=='Class')c('Regular','Workstation','High-Performance/Gaming')else c('Laptop','Desktop','Desktop (All-in-One)')
  v<-unique(as.character(v));v<-v[!is.na(v)&nzchar(v)];stats::setNames(c('',v),c('Not specified',v))
}
pc_bulk_plan <- function(raw,existing,store,defaults=list(),allow_similar=FALSE){
  data<-raw;errors<-notes<-rep('',nrow(raw));outcome<-rep('Ready',nrow(raw));targets<-rep('',nrow(raw));changes<-vector('list',nrow(raw));seen<-list()
  existing_tag<-if('Asset Tag'%in%names(existing))'Asset Tag'else'Asset Number'
  val<-function(frame,column){if(column%in%names(frame))as.character(frame[[column]])else rep('',nrow(frame))}
  for(i in seq_len(nrow(data))){
    row<-data[i,,drop=FALSE];issue<-note<-character();target<-integer()
    if(!nzchar(pc_bulk_text(row[['Asset Tag']]))&&nzchar(pc_bulk_key(row[['Host Name']]))){row[['Asset Tag']]<-pc_bulk_text(row[['Host Name']]);note<-c(note,'Asset Tag defaulted from Host Name.')}
    tag<-pc_bulk_key(row[['Asset Tag']]);if(nzchar(tag)){
      target<-which(pc_bulk_key(val(existing,existing_tag))==tag)
      if(length(target)>1L){issue<-c(issue,'This Asset Tag occurs more than once in existing Computers. Resolve it before updating.');target<-integer()}
    }
    if(length(target)==1L){
      targets[i]<-val(existing,'Item ID')[target]
      clear<-if('.clear_fields'%in%names(row))strsplit(pc_bulk_text(row$.clear_fields),'|',fixed=TRUE)[[1]]else character()
      for(column in pc_bulk_columns){native<-if(column=='Asset Tag')existing_tag else if(column=='Location'&&!'Location'%in%names(existing))'Storage Location'else column
        if(!nzchar(pc_bulk_text(row[[column]]))&&!column%in%clear&&native%in%names(existing))row[[column]]<-pc_bulk_text(existing[[native]][target])
      }
    }
    for(column in c('Form Factor','Class','Assigned User','PC Status','Location'))if(!nzchar(pc_bulk_text(row[[column]])))row[[column]]<-pc_bulk_text(defaults[[column]])
    type<-tolower(pc_bulk_text(row[['Form Factor']]));if(type%in%c('aio','all-in-one','desktop (all-in-one)'))row[['Form Factor']]<-'Desktop (All-in-One)'
    if(type%in%c('laptop','notebook','笔记本','笔记本电脑'))row[['Form Factor']]<-'Laptop'else if(type%in%c('desktop','台式机','台式电脑'))row[['Form Factor']]<-'Desktop'
    if(!row[['Form Factor']]%in%c('Laptop','Desktop','Desktop (All-in-One)'))issue<-c(issue,'Choose Laptop or Desktop for Form Factor.')
    level<-tolower(pc_bulk_text(row[['Class']]))
    inferred<-classify_dell_device(paste(row[['Manufacturer']],row[['Model']],row[['Host Name']]))
    if((!nzchar(pc_bulk_text(row[['Form Factor']]))||(!nzchar(pc_bulk_text(raw[['Form Factor']][i]))&&!nzchar(pc_bulk_text(defaults[['Form Factor']]))&&nzchar(pc_bulk_text(raw[['Model']][i]))))&&inferred$form_factor!='Unknown'){row[['Form Factor']]<-inferred$form_factor;issue<-setdiff(issue,'Choose Laptop or Desktop for Form Factor.')}
    if(!nzchar(level)||(!nzchar(pc_bulk_text(raw[['Class']][i]))&&!nzchar(pc_bulk_text(defaults[['Class']]))&&nzchar(pc_bulk_text(raw[['Model']][i])))){level<-tolower(inferred$performance_class);note<-c(note,'Class assigned by the local device-name rules; review before saving.')}
    if(level=='regular')row[['Class']]<-'Regular'else if(level=='workstation')row[['Class']]<-'Workstation'else if(level%in%c('gaming','high-performance/gaming'))row[['Class']]<-'High-Performance/Gaming'else if(nzchar(level))issue<-c(issue,'Choose Regular, Workstation or High-Performance/Gaming for Class.')
    user<-pc_bulk_text(row[['Assigned User']]);if(tolower(user)%in%c('public','shared','公用','公共'))user<-'Public'
    if(nzchar(user)){user<-inventory_user_names(user,get_sheet(store,'User_Access'));if(!user%in%unname(pc_bulk_choices(store,'Assigned User')))issue<-c(issue,'Assigned User is not a member or Public.')};row[['Assigned User']]<-user
    status<-pc_bulk_text(row[['PC Status']]);states<-unname(pc_bulk_choices(store,'PC Status'));hit<-match(tolower(status),tolower(states))
    if(is.na(hit)&&(!length(target)||!identical(status,pc_bulk_text(existing[['PC Status']][target]))))issue<-c(issue,'Choose a PC Status from the configured list.')else if(!is.na(hit))row[['PC Status']]<-states[hit]
    location<-pc_bulk_text(row[['Location']]);locations<-location_choice_values(store);old_location<-if(length(target))pc_bulk_text(val(existing,if('Location'%in%names(existing))'Location'else'Storage Location')[target])else''
    if(nzchar(location)&&!location%in%locations&&!identical(location,old_location))issue<-c(issue,'Choose Location from the system Locations list.')
    for(column in c('Application Date','Purchase Date','Warranty End Date'))row[[column]]<-tryCatch(pc_bulk_date(row[[column]]),error=function(e){issue<<-c(issue,paste(column,conditionMessage(e)));pc_bulk_text(row[[column]])})
    if(!nzchar(pc_bulk_text(row[['Item Name']])))row[['Item Name']]<-trimws(paste(row[['Manufacturer']],row[['Model']],row[['Asset Tag']]))
    if(!nzchar(pc_bulk_text(row[['Item Name']])))row[['Item Name']]<-pc_bulk_text(row[['Form Factor']])
    if(!nzchar(tag)&&!nzchar(pc_bulk_key(row[['Serial Number']]))&&!nzchar(pc_bulk_text(row[['Configuration Summary']]))&&!nzchar(pc_bulk_text(row[['Model']])))issue<-c(issue,'Provide an asset tag, host name, model, serial number or configuration.')
    row[['Stock Quantity']]<-'1';row[['Unit']]<-'EA'
    if(any(nchar(as.character(row[1,]),type='chars')>30000L))issue<-c(issue,'A field is too long; shorten it before importing.')
    duplicate<-FALSE
    if(nzchar(tag)){
      if(!is.null(seen[[tag]])){duplicate<-TRUE;issue<-c(issue,paste('Asset Tag repeats source row',seen[[tag]],'in this batch.'))}else seen[[tag]]<-i
    }else note<-c(note,'No Asset Tag or Host Name; identity checking is limited.')
    for(column in c('Serial Number','Host Name')){
      key<-pc_bulk_key(row[[column]]);if(!nzchar(key))next
      found<-which(pc_bulk_key(val(existing,column))==key);other<-setdiff(found,target)
      if(length(other))issue<-c(issue,paste(column,'also matches a different computer:',paste(val(existing,'Item ID')[other],collapse=', '),'. Verify Asset Tag; no automatic replacement.'))
    }
    if(!nzchar(tag)&&!allow_similar){same<-which(pc_bulk_key(val(existing,'Model'))==pc_bulk_key(row[['Model']])&nzchar(pc_bulk_key(row[['Model']])));if(length(same))issue<-c(issue,'A similar model without an asset tag exists. Review the identity before adding.')}
    diff<-data.frame(Field=character(),Before=character(),After=character(),check.names=FALSE)
    if(length(target))for(column in pc_directory_fields){native<-if(column=='Asset Tag')existing_tag else if(column=='Location'&&!'Location'%in%names(existing))'Storage Location'else column
      before<-pc_bulk_text(val(existing,native)[target]);after<-pc_bulk_text(row[[column]])
      if(!identical(before,after))diff<-rbind(diff,data.frame(Field=column,Before=before,After=after,check.names=FALSE))
    }
    changes[[i]]<-diff
    if(duplicate)outcome[i]<-'Duplicate'else if(length(issue))outcome[i]<-'Review'else if(length(target))outcome[i]<-if(nrow(diff))'Update'else'Unchanged'
    if(outcome[i]=='Update')note<-c(note,paste('Asset Tag matches',targets[i],':',paste(diff$Field,collapse=', ')))
    if(outcome[i]=='Unchanged')note<-c(note,'Asset Tag already exists; imported values are unchanged.')
    errors[i]<-paste(unique(issue),collapse=' ');notes[i]<-paste(unique(note),collapse=' ');data[i,]<-row
  }
  list(data=data,outcome=outcome,checks=ifelse(nzchar(errors),errors,notes),ready=which(outcome%in%c('Ready','Update')),targets=targets,changes=changes)
}
pc_bulk_commit <- function(store,plan,selected,base_signature,source='pasted text',copy_file=file.copy){
  if(!has_permission(store,'Manage Inventory'))stop('Manage Inventory permission is required.')
  selected<-sort(unique(suppressWarnings(as.integer(selected))))
  if(any(plan$outcome[selected]=='Ready',na.rm=TRUE))inventory_require_add(store)  # new computers are admin-only; reviewed updates stay open
  if(!length(selected)||anyNA(selected)||any(selected<1L|selected>nrow(plan$data)))stop('Select at least one ready computer or reviewed update.')
  if(any(!selected%in%plan$ready))stop('One selected row needs review, is unchanged or repeats an asset tag. Review the selection.')
  modules<-c('INV_PC','ID_Counters');paths<-vapply(modules,function(n)module_disk_path(store,n),character(1))
  locks<-character();on.exit(for(lock in rev(locks))unlink(lock,recursive=TRUE),add=TRUE)
  for(path in rev(paths)){lock<-paste0(path,'.saving');if(!dir.create(lock,showWarnings=FALSE))stop('Another save is in progress. Refresh and retry.');locks<-c(locks,lock)}
  assert_module_current(store,'INV_PC')
  if(!identical(module_file_signature(paths[['INV_PC']]),base_signature))stop('Computers changed after preview. Preview again before saving.')
  existing<-pc_directory_data(store)
  check<-pc_bulk_plan(plan$data[selected,,drop=FALSE],existing,store,allow_similar=TRUE)
  if(length(check$ready)!=length(selected)||!identical(as.character(check$targets),as.character(plan$targets[selected])))stop('A selected identity or value changed. Preview again; no records saved.')
  adding<-which(check$outcome=='Ready');updating<-which(check$outcome=='Update')
  counters<-read_first_sheet(paths[['ID_Counters']]);new_ids<-character()
  if(length(adding)){
    index<-which(counters[['Data Module']]=='INV_PC');if(length(index)!=1L)stop('The Computers ID counter is missing or ambiguous.')
    prefix<-toupper(pc_bulk_text(counters[['Prefix']][index]));if(!grepl('^[A-Z0-9]{1,8}$',prefix))stop('The Computers ID prefix is invalid.')
    last<-suppressWarnings(as.numeric(counters[['Last Number']][index]));if(!is.finite(last))last<-0
    old_ids<-as.character(existing[['Item ID']]);matches<-old_ids[!is.na(old_ids)&grepl(paste0('^GULAB-',prefix,'-[0-9]{8}$'),old_ids)]
    if(length(matches))last<-max(last,as.numeric(sub('^.*-','',matches)))
    if(last+length(adding)>99999999)stop('The Computers ID counter is full.')
    numbers<-last+seq_along(adding);new_ids<-sprintf('GULAB-%s-%08d',prefix,as.integer(numbers))
    counters[['Last Number']][index]<-as.character(tail(numbers,1L));if('Next ID Preview'%in%names(counters))counters[['Next ID Preview']][index]<-sprintf('GULAB-%s-%08d',prefix,as.integer(tail(numbers,1L)+1L))
  }
  combined<-existing;ids<-check$targets
  for(k in seq_along(selected)){
    if(k%in%adding){row<-existing[rep(NA_integer_,1L),,drop=FALSE];row[]<-'';row[['Item ID']]<-new_ids[match(k,adding)];row$.row_id<-if(nrow(combined))max(combined$.row_id)+1L else 1L;combined<-rbind(combined,row);j<-nrow(combined);ids[k]<-row[['Item ID']]}else{j<-which(as.character(combined[['Item ID']])==check$targets[k]);if(length(j)!=1L)stop('The update target is no longer available.')}
    for(column in pc_bulk_columns)if(column%in%names(combined))combined[[column]][j]<-check$data[[column]][k]
    if('History'%in%names(combined)){origin<-if('.source_file'%in%names(check$data))pc_bulk_text(check$data$.source_file[k])else source;entry<-paste(format(Sys.time(),'%Y-%m-%d %H:%M:%S'),audit_actor(store),if(k%in%adding)'Imported new computer'else'Updated from import',origin,sep=' | ');combined$History[j]<-paste(c(pc_bulk_text(combined$History[j]),entry)[nzchar(c(pc_bulk_text(combined$History[j]),entry))],collapse='\n')}
  }
  tags<-pc_bulk_key(combined[['Asset Tag']]);if(anyDuplicated(tags[nzchar(tags)]))stop('Asset Tag must be unique. Nothing was saved.')
  if(anyDuplicated(combined[['Item ID']]))stop('Duplicate internal computer ID; nothing was saved.')
  combined<-pc_directory_stamp(combined,ids)
  tables<-list(INV_PC=combined,ID_Counters=counters)
  if(!length(adding)){modules<-'INV_PC';paths<-paths['INV_PC'];tables<-tables['INV_PC']}
  before<-unname(tools::md5sum(paths));staged<-character(length(paths));backup<-character(length(paths));changed<-integer()
  on.exit(unlink(staged),add=TRUE)
  folder<-file.path(store$backup_root,'computer_bulk_import',paste0(format(Sys.time(),'%Y%m%d_%H%M%S'),'_',sample.int(999999L,1L)));dir.create(folder,recursive=TRUE)
  for(i in seq_along(paths)){
    backup[i]<-file.path(folder,paste0(modules[i],'.before.xlsx'))
    if(!copy_file(paths[i],backup[i],overwrite=FALSE)||!identical(unname(tools::md5sum(backup[i])),before[i]))stop('Backup verification failed. No records saved.')
    staged[i]<-tempfile('computer_import_',tmpdir=dirname(paths[i]),fileext='.xlsx')
    write_verified_workflow_file(tables[[modules[i]]],staged[i],modules[i])
  }
  installed<-unname(tools::md5sum(staged));journal<-list(status='prepared',paths=paths,before=before,installed=installed,ids=ids);saveRDS(journal,file.path(folder,'transaction.rds'))
  tryCatch({
    if(!identical(unname(tools::md5sum(paths)),before))stop('Files changed during preparation; no replacement was made.')
    for(i in seq_along(paths)){changed<-c(changed,i);if(!copy_file(staged[i],paths[i],overwrite=TRUE)||!identical(unname(tools::md5sum(paths[i])),installed[i]))stop('Could not verify the saved computer batch.')}
    journal$status<-'committed';saveRDS(journal,file.path(folder,'transaction.rds'))
  },error=function(e){
    failed<-integer()
    for(i in rev(changed))if(unname(tools::md5sum(paths[i]))%in%c(before[i],installed[i])){if(!copy_file(backup[i],paths[i],overwrite=TRUE)||!identical(unname(tools::md5sum(paths[i])),before[i]))failed<-c(failed,i)}else failed<-c(failed,i)
    journal$status<-if(length(failed))'recovery_required'else'rolled_back';saveRDS(journal,file.path(folder,'transaction.rds'))
    stop(conditionMessage(e),if(length(failed))paste0(' Restore the backup at: ',folder)else' Original files restored; no records were added.')
  })
  for(module in modules){store$sheets[[module]]<-tables[[module]];update_module_signature(store,module)}
  store$dirty<-FALSE;store$last_saved<-Sys.time();dirty<-shiny::isolate(store$overview_dirty);if(is.function(dirty))dirty(TRUE)
  for(id in ids)safe_append_audit_log(store,'Batch import computer','INV_PC',id,details=paste('Reviewed new record from',source))
  list(added=length(adding),updated=length(updating),ids=ids,backup=folder)
}
pc_bulk_diff_ui <- function(diff){shiny::tags$table(class='table table-condensed',shiny::tags$thead(shiny::tags$tr(lapply(c('Field','Saved value','Imported value'),shiny::tags$th))),shiny::tags$tbody(lapply(seq_len(nrow(diff)),function(i)shiny::tags$tr(shiny::tags$td(diff$Field[i]),shiny::tags$td(diff$Before[i]),shiny::tags$td(diff$After[i])))))}
pc_bulk_button <- function(id)shiny::actionButton(id,'Import',class='btn-primary-soft')
pc_bulk_entry <- function(id,definition,can_manage=TRUE)if(identical(definition$sheet,'INV_PC')&&isTRUE(can_manage))pc_bulk_button(id)else NULL
pc_bulk_preview_callback <- function(data,columns,store,ns,selected=seq_len(nrow(data)),token=''){
  configs<-lapply(c('Form Factor','Class','Assigned User','PC Status','Location'),function(column){v<-pc_bulk_choices(store,column);list(column=column,index=match(column,columns)-1L,options=lapply(seq_along(v),function(i)list(value=unname(v[i]),label=names(v)[i])))})
  originals<-lapply(seq_len(nrow(data)),function(i)as.list(data[i,c('Form Factor','Class','Assigned User','PC Status','Location'),drop=FALSE]));names(originals)<-as.character(seq_len(nrow(data)))
  j<-function(x)jsonlite::toJSON(x,auto_unbox=TRUE)
  htmlwidgets::JS(paste0('var configs=',j(configs),',originals=',j(originals),',chosen=new Set(',jsonlite::toJSON(as.integer(selected),auto_unbox=FALSE),'),batchToken=',j(token),',previewId=',j(ns('pc_bulk_preview')),';',
    'function pcBulkDraw(){table.rows({page:"current"}).every(function(){var row=this.data(),ri=this.index(),id=Number(row[1]),cell=table.cell(ri,0).node();$(cell).empty().append($("<input>").attr({type:"checkbox","aria-label":"Select computer "+id}).addClass("pc-bulk-select").prop("checked",chosen.has(id)).data("sourceRow",id));',
    'cell=table.cell(ri,2).node();$(cell).empty().append($("<button>").attr({type:"button","aria-label":"Edit computer "+id}).addClass("btn btn-sm btn-light pc-bulk-edit").text("Edit").data("sourceRow",id));',
    'configs.forEach(function(c){var cell=table.cell(ri,c.index).node();if(!cell)return;var old=String((originals[String(id)]||{})[c.column]||""),s=$("<select>").addClass("pc-bulk-choice").attr("aria-label",c.column).css({maxWidth:"100%",minWidth:"100px"}),found=false;c.options.forEach(function(o){s.append($("<option>").val(o.value).text(o.label));if(o.value===old)found=true;});if(!found)s.append($("<option>").val(old).text(old+" (review)"));s.val(old).data({sourceRow:id,column:c.column});$(cell).empty().append(s);});});}',
    'window.gulabPcBulkTables=window.gulabPcBulkTables||{};window.gulabPcBulkTables[previewId]=function(rows){chosen=new Set((Array.isArray(rows)?rows:[rows]).map(Number));pcBulkDraw();};',
    'if(!window.gulabPcBulkSelectHandler){Shiny.addCustomMessageHandler("gulab.pcBulkSelect",function(m){var sync=window.gulabPcBulkTables[m.id];if(sync)sync(m.rows);});window.gulabPcBulkSelectHandler=true;}',
    'table.off(".pcBulk");table.on("draw.pcBulk column-visibility.pcBulk",pcBulkDraw);table.on("mousedown.pcBulk click.pcBulk dblclick.pcBulk","select.pc-bulk-choice,input.pc-bulk-select,button.pc-bulk-edit",function(e){e.stopPropagation();});',
    'table.on("change.pcBulk","input.pc-bulk-select",function(){var s=$(this),id=Number(s.data("sourceRow"));if(s.prop("checked"))chosen.add(id);else chosen.delete(id);Shiny.setInputValue(',j(ns('pc_bulk_selected')),',{rows:Array.from(chosen),token:batchToken,nonce:Date.now()},{priority:"event"});});',
    'table.on("click.pcBulk","button.pc-bulk-edit",function(){Shiny.setInputValue(',j(ns('pc_bulk_edit_row')),',{row:Number($(this).data("sourceRow")),token:batchToken,nonce:Date.now()},{priority:"event"});});',
    'table.on("change.pcBulk","select.pc-bulk-choice",function(e){e.stopPropagation();var s=$(this);s.prop("disabled",true);Shiny.setInputValue(',j(ns('pc_bulk_choice')),',{row:s.data("sourceRow"),column:s.data("column"),value:s.val(),token:batchToken,nonce:Date.now()},{priority:"event"});});pcBulkDraw();'))
}
pc_bulk_server <- function(input,output,session,store,definition,refresh=function(){}){
  if(!identical(definition$sheet,'INV_PC'))return(invisible(NULL))
  ns<-session$ns;draft<-shiny::reactiveVal(NULL);selected<-shiny::reactiveVal(integer());editing<-shiny::reactiveVal(NULL);last_error<-shiny::reactiveVal('');review<-shiny::reactiveVal(NULL);busy<-FALSE
  authorized<-function(){if(!has_permission(store,'Manage Inventory'))stop('You have view-only computer access.')}
  source_token<-function(mode=input$pc_bulk_source)digest::digest(if(identical(mode,'files'))list(mode,input$pc_bulk_files)else list(mode,input$pc_bulk_text),algo='md5')
  fail<-function(e,fallback='Could not complete that action. Prepare a preview and try again.'){
    message<-pc_bulk_error_message(e,fallback);last_error(message);shiny::showNotification(message,type='error',duration=10)
  }
  need_draft<-function(){d<-draft();if(is.null(d))stop('No preview is available. Upload TXT files or click Preview first.');d}
  sync_selection<-function(rows){selected(sort(unique(as.integer(rows))));session$sendCustomMessage('gulab.pcBulkSelect',list(id=ns('pc_bulk_preview'),rows=as.list(selected())))}
  defaults<-shiny::reactive(list('Form Factor'=pc_bulk_text(input$pc_bulk_type),'Class'=pc_bulk_text(input$pc_bulk_class),'Assigned User'=pc_bulk_text(input$pc_bulk_user),'PC Status'=pc_bulk_text(input$pc_bulk_status)))
  plan<-shiny::reactive({d<-draft();shiny::req(d);pc_bulk_plan(d$raw,pc_directory_data(store),store,defaults(),isTRUE(input$pc_bulk_similar))})
  open<-function(){tryCatch({authorized();draft(NULL);selected(integer());editing(NULL);review(NULL);last_error('')
    modal<-shiny::modalDialog(title='Import computers',size='l',easyClose=FALSE,
      shiny::p(class='task-note','Paste device details or upload files, then review the results before saving.'),
      shiny::div(class='pc-import-source',shiny::tabsetPanel(id=ns('pc_bulk_source'),selected='paste',
        shiny::tabPanel('Paste text',value='paste',shiny::textAreaInput(ns('pc_bulk_text'),NULL,width='100%',rows=8,
          placeholder='PC Type: Laptop\nManufacturer: Dell Inc.\nModel: Precision 3581\nHost Name: 001T303400\nCPU: 13th Gen Intel(R) Core(TM) i7-13700H\nRAM (GB): 32\nStorage: 944 GB (C:)\nOperating System: Microsoft Windows 11 Enterprise')),
        shiny::tabPanel('Upload files',value='files',shiny::fileInput(ns('pc_bulk_files'),'TXT, TSV or CSV files',width='100%',multiple=TRUE,accept=c('.txt','.tsv','.csv')),
          shiny::p(class='task-note','Files are previewed automatically. The account after PC_Info_ fills missing users; extra _suffixes are ignored. Up to 2 MB per file, 4 MB total.')))),
      shiny::tags$details(class='pc-import-options',shiny::tags$summary('Defaults (optional)'),
        shiny::fluidRow(shiny::column(3,shiny::selectInput(ns('pc_bulk_type'),'Form factor',pc_bulk_choices(store,'Form Factor'))),shiny::column(3,shiny::selectInput(ns('pc_bulk_class'),'Class',pc_bulk_choices(store,'Class'))),shiny::column(3,shiny::selectInput(ns('pc_bulk_user'),'User',pc_bulk_choices(store,'Assigned User'))),shiny::column(3,shiny::selectInput(ns('pc_bulk_status'),'Status',pc_bulk_choices(store,'PC Status')))),
        shiny::checkboxInput(ns('pc_bulk_similar'),'Allow similar computers without device identifiers after review',FALSE)),
      shiny::div(class='pc-import-previewbar',shiny::actionButton(ns('pc_bulk_preview_button'),'Preview',class='btn-primary-soft'),shiny::uiOutput(ns('pc_bulk_actions'))),
      shiny::uiOutput(ns('pc_bulk_message')),shiny::uiOutput(ns('pc_bulk_summary')),shiny::uiOutput(ns('pc_bulk_editor')),DT::DTOutput(ns('pc_bulk_preview')),shiny::uiOutput(ns('pc_bulk_update_review')),
      footer=shiny::tagList(shiny::modalButton('Cancel'),shiny::actionButton(ns('pc_bulk_save'),'Save',class='btn-primary',disabled=TRUE)))
    modal<-htmltools::tagAppendAttributes(modal,class='gulab-computers-import')
    shiny::showModal(modal)
  },error=function(e)fail(e))}
  shiny::observeEvent(input$pc_bulk_open,open());shiny::observeEvent(input$pc_bulk_from_add,open())
  build_preview<-function(mode=input$pc_bulk_source){
    tryCatch({authorized();last_error('');editing(NULL);review(NULL);assert_module_current(store,'INV_PC')
      if(identical(mode,'files')){
        result<-shiny::withProgress(message='Reading computer files',value=0,
          pc_bulk_read_files(input$pc_bulk_files,get_sheet(store,'User_Access'),function(value,detail)shiny::setProgress(value=value,detail=detail)))
        source<-paste('TXT file(s):',paste(basename(input$pc_bulk_files$name),collapse=', '))
      }else{
        mode<-'paste';result<-pc_bulk_parse(pc_bulk_text(input$pc_bulk_text));result$files<-NULL;source<-'pasted text'
      }
      p<-pc_bulk_plan(result$data,pc_directory_data(store),store,defaults(),isTRUE(input$pc_bulk_similar))
      selected(p$ready)
      draft(list(raw=result$data,warnings=result$warnings,files=result$files,signature=module_file_signature(module_disk_path(store,'INV_PC')),token=source_token(mode),mode=mode,batch=digest::digest(list(Sys.time(),runif(1))),source=source))
    },error=function(e){draft(NULL);selected(integer());fail(e)})
  }
  shiny::observeEvent(input$pc_bulk_preview_button,build_preview())
  shiny::observeEvent(input$pc_bulk_files,{files<-input$pc_bulk_files;if(is.data.frame(files)&&nrow(files))build_preview('files')},ignoreNULL=TRUE)
  output$pc_bulk_actions<-shiny::renderUI({d<-draft();if(is.null(d)||!nrow(d$raw))return(NULL)
    shiny::div(class='pc-preview-selection',shiny::actionButton(ns('pc_bulk_select_ready'),'Select changes',class='btn-light'),shiny::actionButton(ns('pc_bulk_select_none'),'Clear',class='btn-light'))
  })
  shiny::observe({d<-draft();rows<-selected();valid<-FALSE
    if(!is.null(d)){p<-plan();valid<-length(rows)>0L&&all(rows%in%p$ready)&&is.null(editing())&&is.null(review())}
    session$sendCustomMessage('gulab.pcControls',list(controls=list(list(id=ns('pc_bulk_save'),enabled=valid,label=if(valid)paste0('Save (',length(rows),')')else'Save',title='Save checked new records and reviewed changes'))))
  })
  output$pc_bulk_message<-shiny::renderUI({message<-last_error();if(!nzchar(message))return(NULL);shiny::div(class='alert alert-danger',role='alert',message)})
  output$pc_bulk_summary<-shiny::renderUI({d<-draft();if(is.null(d))return(NULL);p<-plan();files<-d$files;bad<-if(is.null(files))integer()else which(files$Result=='Failed')
    shiny::tagList(
      if(!is.null(files))shiny::p(class='task-note',paste(nrow(files),'files uploaded ·',sum(files$Result=='Read'),'read ·',length(bad),'failed ·',nrow(p$data),'computers found.')),
      shiny::p(class='task-note',paste(sum(p$outcome=='Ready'),'new ·',sum(p$outcome=='Update'),'changed ·',sum(p$outcome=='Review'),'need review ·',length(selected()),'checked.')),
      if(length(bad))shiny::div(class='alert alert-warning',role='alert',shiny::strong('Failed files were excluded from this preview.'),shiny::tags$ul(lapply(bad,function(i)shiny::tags$li(paste0(files$File[i],': ',files$Message[i]))))),
      if(!is.null(files))shiny::tags$details(shiny::tags$summary('File results'),shiny::tags$table(class='table table-condensed',shiny::tags$thead(shiny::tags$tr(lapply(c('File','Computers','Result'),shiny::tags$th))),shiny::tags$tbody(lapply(seq_len(nrow(files)),function(i)shiny::tags$tr(shiny::tags$td(files$File[i]),shiny::tags$td(files$Computers[i]),shiny::tags$td(files$Result[i])))))),
      if(length(d$warnings))shiny::tags$details(shiny::tags$summary('User matching and source notes'),shiny::tags$ul(lapply(d$warnings,shiny::tags$li))))
  })
  preview_columns<-c('Asset Tag','Form Factor','Class','Assigned User','Serial Number','Host Name','Location','PC Status','Application Date','Configuration Summary','Manufacturer','Model','Operating System','Notes')
  output$pc_bulk_preview<-DT::renderDT({d<-draft();shiny::req(d);p<-plan();shiny::req(nrow(p$data)>0L)
    origin<-if('.source_file'%in%names(p$data))as.character(p$data$.source_file)else rep('Pasted text',nrow(p$data))
    display<-data.frame(Select=rep('',nrow(p$data)),`Source Row`=seq_len(nrow(p$data)),Edit=rep('',nrow(p$data)),Result=p$outcome,p$data[,preview_columns,drop=FALSE],Source=origin,Check=p$checks,check.names=FALSE)
    DT::datatable(display,rownames=FALSE,escape=TRUE,selection='none',callback=pc_bulk_preview_callback(p$data,names(display),store,ns,shiny::isolate(selected()),d$batch),options=list(paging=FALSE,scrollX=TRUE,scrollY='min(42vh, 440px)',dom='ti',order=list(),columnDefs=list(list(orderable=FALSE,targets=c(0L,2L)),list(visible=FALSE,targets=1L))),class='stripe hover')
  },server=FALSE)
  event_current<-function(event){d<-need_draft();if(!identical(pc_bulk_text(event$token),d$batch))stop('The preview changed. Use the controls in the current preview.');d}
  shiny::observeEvent(input$pc_bulk_selected,{
    tryCatch({authorized();e<-input$pc_bulk_selected;d<-event_current(e);rows<-sort(unique(as.integer(unlist(e$rows))));if(anyNA(rows)||any(rows<1L|rows>nrow(d$raw)))stop('That selection is not available.');selected(rows);last_error('')},error=function(e)fail(e))
  })
  shiny::observeEvent(input$pc_bulk_select_ready,{tryCatch({authorized();need_draft();last_error('');sync_selection(plan()$ready)},error=function(e)fail(e))})
  shiny::observeEvent(input$pc_bulk_select_none,{last_error('');sync_selection(integer())})
  start_edit<-function(row){d<-need_draft();row<-as.integer(row);if(length(row)!=1L||is.na(row)||row<1L||row>nrow(d$raw))stop('Select one computer to edit, or use its row Edit button.');last_error('');editing(row)}
  shiny::observeEvent(input$pc_bulk_edit_selected,{tryCatch({authorized();start_edit(selected())},error=function(e)fail(e))})
  shiny::observeEvent(input$pc_bulk_edit_row,{tryCatch({authorized();event_current(input$pc_bulk_edit_row);start_edit(input$pc_bulk_edit_row$row)},error=function(e)fail(e))})
  editor_fields<-unique(c('Asset Tag','Form Factor','Class','Assigned User','PC Status','Location','Serial Number','Host Name','Location','Manufacturer','Model','Operating System','Application Date','Purchase Date','Warranty End Date','Configuration Summary','Notes'))
  editor_id<-function(column)paste0('pc_bulk_edit_value_',match(column,editor_fields))
  output$pc_bulk_editor<-shiny::renderUI({row<-editing();if(is.null(row))return(NULL);d<-draft();shiny::req(d);values<-shiny::isolate(plan()$data[row,,drop=FALSE])
    control<-function(column){value<-pc_bulk_text(values[[column]]);id<-ns(editor_id(column))
      if(column%in%c('Form Factor','Class','Assigned User','PC Status','Location')){
        choices<-pc_bulk_choices(store,column);if(!value%in%unname(choices))choices<-c(choices,stats::setNames(value,paste(value,'(review)')))
        shiny::selectInput(id,column,choices,selected=value)
      }else if(column%in%c('Configuration Summary','Notes'))shiny::textAreaInput(id,column,value,rows=2)
      else shiny::textInput(id,column,value)
    }
    shiny::div(class='well pc-import-editor',shiny::strong(paste('Edit',pc_bulk_text(values[['Asset Tag']]),'— preview changes')),
      if(nrow(shiny::isolate(plan()$changes[[row]])))pc_bulk_diff_ui(shiny::isolate(plan()$changes[[row]])),
      shiny::fluidRow(lapply(editor_fields,function(column)shiny::column(if(column%in%c('Configuration Summary','Notes'))6 else 4,control(column)))),
      shiny::actionButton(ns('pc_bulk_edit_apply'),'Apply',class='btn-primary-soft'),shiny::actionButton(ns('pc_bulk_edit_cancel'),'Close',class='btn-light'))
  })
  shiny::observeEvent(input$pc_bulk_edit_cancel,editing(NULL))
  shiny::observeEvent(input$pc_bulk_edit_apply,{
    tryCatch({authorized();d<-need_draft();row<-editing();if(is.null(row))stop('Choose a computer to edit first.')
      clear<-character();for(column in editor_fields){value<-pc_bulk_text(input[[editor_id(column)]]);d$raw[[column]][row]<-value;if(!nzchar(value))clear<-c(clear,column)}
      if(!'.clear_fields'%in%names(d$raw))d$raw$.clear_fields<-rep('',nrow(d$raw));d$raw$.clear_fields[row]<-paste(clear,collapse='|')
      selected(sort(unique(c(selected(),row))));draft(d);editing(NULL);last_error('')
    },error=function(e)fail(e))
  })
  shiny::observeEvent(input$pc_bulk_choice,{
    tryCatch({authorized();e<-input$pc_bulk_choice;d<-event_current(e);i<-as.integer(e$row);column<-pc_bulk_text(e$column)
      if(length(i)!=1L||is.na(i)||i<1L||i>nrow(d$raw)||!column%in%c('Form Factor','Class','Assigned User','PC Status','Location'))stop('That preview choice is not available.')
      value<-pc_bulk_text(e$value);if(!value%in%unname(pc_bulk_choices(store,column)))stop('Choose a value from the dropdown.')
      d$raw[[column]][i]<-value;draft(d);last_error('')
    },error=function(e)fail(e))
  })
  finish_import<-function(p,rows,d){
    result<-shiny::withProgress(message='Saving computers',value=.2,pc_bulk_commit(store,p,rows,d$signature,d$source))
    draft(NULL);selected(integer());editing(NULL);review(NULL);shiny::removeModal();refresh();saved_notice(paste(result$added,'added ·',result$updated,'updated.'))
  }
  output$pc_bulk_update_review<-shiny::renderUI({r<-review();if(is.null(r))return(NULL)
    updates<-r$rows[r$plan$outcome[r$rows]=='Update']
    shiny::div(class='well',shiny::strong(paste('Confirm changes to',length(updates),'existing computers')),
      shiny::p(class='task-note','Asset Tag identifies the existing computer. Only the changes below replace saved values; existing record IDs are retained.'),
      shiny::div(style='max-height:280px;overflow:auto;',lapply(updates,function(i)shiny::tagList(shiny::h5(paste('Asset Tag:',r$plan$data[['Asset Tag']][i])),pc_bulk_diff_ui(r$plan$changes[[i]])))),
      shiny::actionButton(ns('pc_bulk_confirm_updates'),'Confirm changes',class='btn-primary'),shiny::actionButton(ns('pc_bulk_cancel_updates'),'Back',class='btn-light'))
  })
  shiny::observeEvent(input$pc_bulk_cancel_updates,review(NULL))
  shiny::observeEvent(input$pc_bulk_save,{
    if(busy)return();busy<<-TRUE;on.exit(busy<<-FALSE,add=TRUE)
    tryCatch({authorized();last_error('');d<-need_draft();if(!identical(d$mode,input$pc_bulk_source)||!identical(d$token,source_token()))stop('The source text or files changed. Preview again before saving.')
      if(!is.null(editing()))stop('Apply the editor changes or close the editor before saving.')
      p<-plan();rows<-selected();if(!length(rows)||any(!rows%in%p$ready))stop('Select new records or reviewed updates. Unchanged rows and repeated tags do not need to be saved.')
      if(any(p$outcome[rows]=='Update'))review(list(plan=p,rows=rows,draft=d,fingerprint=digest::digest(list(p$data,p$targets,rows))))else finish_import(p,rows,d)
    },error=function(e)fail(e))
  })
  shiny::observeEvent(input$pc_bulk_confirm_updates,{
    if(busy)return();busy<<-TRUE;on.exit(busy<<-FALSE,add=TRUE)
    tryCatch({authorized();r<-review();if(is.null(r))stop('Review the updates before confirming.')
      d<-need_draft();p<-plan();if(!identical(d$batch,r$draft$batch)||!identical(d$token,source_token())||!identical(digest::digest(list(p$data,p$targets,selected())),r$fingerprint))stop('The preview or selection changed. Review the updates again before confirming.')
      finish_import(r$plan,r$rows,r$draft)
    },error=function(e){review(NULL);fail(e)})
  })
  invisible(NULL)
}
