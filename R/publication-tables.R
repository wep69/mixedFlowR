# Publication is a presentation layer; do not refit, adjust P values or fill missing cells.
.mf_publication_meta <- function(z,component,language) {
  pt <- language=="pt"; tr <- function(a,b) if(pt) a else b
  info <- attr(z,"inference",exact=TRUE)
  labels <- c(df_method=tr("M\u00e9todo de GL","DF method"),adjust=tr("Ajuste","Adjustment"),
              alpha=tr("Alfa","Alpha"),level=tr("N\u00edvel do IC","CI level"),
              display_scale=tr("Escala de apresenta\u00e7\u00e3o","Display scale"),test_scale=tr("Escala do teste","Test scale"),
              family_scope=tr("Fam\u00edlia de testes","Test family"),design_status=tr("Auditoria","Design audit"),
              weights=tr("Pondera\u00e7\u00e3o","Weights"),method=tr("M\u00e9todo","Method"))
  out <- character()
  for(nm in intersect(names(labels),names(info))) {
    v <- info[[nm]]
    if(is.atomic(v)&&length(v)&&!all(is.na(v))) out <- c(out,paste0(labels[[nm]],": ",paste(v,collapse=", ")))
  }
  b <- attr(z,"bootstrap",exact=TRUE)
  if(is.list(b)) for(nm in intersect(c("B","seed","level","failed_refits","singular_refits","scope","adjust","alpha","ddf","test_scale"),names(b)))
    if(is.atomic(b[[nm]])&&length(b[[nm]])) out <- c(out,paste0("Bootstrap ",nm,": ",paste(b[[nm]],collapse=", ")))
  f <- attr(z,"families",exact=TRUE)
  if(is.data.frame(f)&&"status"%in%names(f)) out <- c(out,paste0(tr("Fam\u00edlias com letras","Families with letters"),": ",sum(f$status=="letters_returned",na.rm=TRUE)," / ",nrow(f)))
  if(component=="factorial") {
    prov<-attr(z,"publication_provenance",exact=TRUE)
    if(length(prov$engine)) out<-c(out,paste0(tr("Motor","Engine"),": ",prov$engine))
    if(length(prov$formula)) out<-c(out,paste0(tr("Modelo","Model"),": ",prov$formula))
    else out<-c(out,tr("F\u00f3rmula n\u00e3o registrada nesta tabela de origem.","Formula not recorded in this source table."))
    out <- c(out,tr("Letras comparam um fator dentro de cada combina\u00e7\u00e3o dos demais; s\u00edmbolos iguais n\u00e3o demonstram equival\u00eancia. IC pontuais; letras ausentes n\u00e3o significam igualdade.","Letters compare one factor within combinations of the others; shared symbols do not establish equivalence. Pointwise CIs; missing letters do not mean equality."),
      tr("A escala de resposta \u00e9 retrotransformada da grade EMM, n\u00e3o integrada sobre efeitos aleat\u00f3rios. Contagens de observa\u00e7\u00f5es n\u00e3o s\u00e3o repeti\u00e7\u00f5es independentes.","Response scale is back-transformed from the EMM grid, not integrated over random effects. Observation counts are not independent replicates."))
  }
  if(component=="contrasts") out <- c(out,tr("IC pontuais podem n\u00e3o corresponder \u00e0s decis\u00f5es ajustadas. Consulte o escopo do intervalo e a fam\u00edlia de cada contraste.","Pointwise CIs may not match adjusted decisions. Check interval scope and test family for each contrast."))
  unique(out)
}

.mf_publication_factorial <- function(z) {
  info <- attr(z,"inference",exact=TRUE); f <- info$factors
  if(!is.data.frame(z)||!nrow(z)||!is.character(f)||length(f)<1L||length(f)>3L||anyDuplicated(f)||!all(f%in%names(z))||anyNA(z[f])||anyDuplicated(z[f]))
    stop("Publication requires a unique audited factorial grid.",call.=FALSE)
  nm <- attr(z,"display_estimate_name",exact=TRUE)
  if(is.null(nm)) nm <- intersect(c("emmean","estimate","response","rate","prob"),names(z))
  lo <- intersect(c("lower.CL","asymp.LCL"),names(z)); hi <- intersect(c("upper.CL","asymp.UCL"),names(z))
  cols <- c("estimate","SE","df","lower","upper",paste0("letter_",seq_along(f)),paste0("family_",seq_along(f)),paste0("units_",seq_along(f)),paste0("observations_",seq_along(f)),"display_scale","test_scale","df_method","adjust","alpha","level","grid_present","response")
  if(any(f%in%cols)||length(nm)!=1L||!nm%in%names(z)||length(lo)!=1L||length(hi)!=1L||!all(c("SE","df",cols[seq.int(6L,5L+4L*length(f))])%in%names(z)))
    stop("Required publication columns absent or conflicting with factorial keys.",call.=FALSE)
  ledger <- attr(z,"families",exact=TRUE)
  if(!is.data.frame(ledger)||!all(c("family","status","factor")%in%names(ledger))||anyNA(ledger$family)||anyDuplicated(ledger$family)) stop("Family ledger unavailable or ambiguous.",call.=FALSE)
  if(!all(vapply(c(nm,"SE","df",lo,hi),function(k) is.numeric(z[[k]]),logical(1)))) stop("Numeric inference columns required.",call.=FALSE)
  if(any(is.finite(z[[lo]])&is.finite(z[[hi]])&z[[lo]]>z[[hi]])) stop("Invalid confidence bounds.",call.=FALSE)
  ans <- z[f]; ans[] <- lapply(ans,as.character)
  ans$estimate <- z[[nm]]; ans$SE <- z$SE; ans$df <- z$df; ans$lower <- z[[lo]]; ans$upper <- z[[hi]]
  for(j in seq_along(f)) {
    a <- paste0("letter_",j); b <- paste0("family_",j); idx <- match(z[[b]],ledger$family)
    if(anyNA(idx)||anyNA(ledger$status[idx])||anyNA(ledger$factor[idx])||any(ledger$factor[idx]!=f[j])||any(!is.na(z[[a]]) & ledger$status[idx]!="letters_returned")) stop("Letters and family status are inconsistent.",call.=FALSE)
    ans[[a]] <- z[[a]]; ans[[b]] <- z[[b]]
    ans[[paste0("units_",j)]] <- z[[paste0("units_",j)]]
    ans[[paste0("observations_",j)]] <- z[[paste0("observations_",j)]]
  }
  for(k in c("display_scale","test_scale","df_method","adjust","alpha","level")) {
    if(length(info[[k]])!=1L||is.na(info[[k]])) stop("Incomplete inference metadata: ",k,call.=FALSE)
    ans[[k]] <- info[[k]]
  }
  ans$grid_present <- TRUE
  ans
}

.mf_publication_combine <- function(object,layout,language) {
  if(!is.list(object)||is.data.frame(object)||!length(object)||is.null(names(object))||anyNA(names(object))||any(!nzchar(names(object)))||anyDuplicated(names(object))) stop("Supply a uniquely named list of audited factorial tables, one per response.",call.=FALSE)
  f <- attr(object[[1L]],"inference",exact=TRUE)$factors
  if(!all(vapply(object,function(x) identical(attr(x,"inference",exact=TRUE)$factors,f),logical(1)))) stop("Factor names and alphabet order must match across responses.",call.=FALSE)
  tables <- lapply(object,.mf_publication_factorial)
  keys <- unique(do.call(rbind,lapply(tables,function(x) x[f]))); rownames(keys)<-NULL
  if(layout=="long") {
    ans <- do.call(rbind,Map(function(z,nm) {z$response<-nm; z[,c("response",setdiff(names(z),"response")),drop=FALSE]},tables,names(tables)))
  } else {
    ans <- keys
    for(nm in names(tables)) {
      z <- tables[[nm]]; all <- rbind(keys,z[f]); ids <- .mf_design_id(all,f)
      i <- match(ids[seq_len(nrow(keys))],ids[nrow(keys)+seq_len(nrow(z))])
      # Explicit NA for absent cells; never create a synthetic observation or letter.
      block <- z[i,setdiff(names(z),f),drop=FALSE]; block$grid_present <- !is.na(i)
      names(block) <- paste(nm,names(block),sep="__")
      if(anyDuplicated(c(names(ans),names(block)))) stop("Wide response column names collide.",call.=FALSE)
      ans <- cbind(ans,block)
    }
  }
  rownames(ans)<-NULL
  attr(ans,"source_tables")<-object
  attr(ans,"publication_keys")<-if(layout=="long") c("response",f) else f
  attr(ans,"response_notes")<-lapply(object,function(z) .mf_publication_meta(z,"factorial",language))
  ans
}

# Avoid displaying small P values as zero; numeric data are unchanged.
.mf_table_display <- function(z,digits) {
  d<-z
  pcols<-grep("(^|__)(p[.]value|p[.]raw|p_raw|p_within|Pr[(][^)]*[)])$",names(d),value=TRUE)
  for(k in pcols) if(is.numeric(d[[k]])) d[[k]]<-format.pval(d[[k]],digits=max(1L,digits),eps=10^(-max(1L,digits)))
  d
}

.mf_table_flex <- function(z,digits,caption,foot) {
  .mf_need("flextable","Word-ready table rendering")
  d<-.mf_table_display(z,digits)
  ft<-flextable::flextable(d)
  num<-names(d)[vapply(d,is.numeric,logical(1))]
  if(length(num)) ft<-flextable::colformat_double(ft,j=num,digits=digits,na_str="NA",nan_str="NaN")
  ft<-flextable::theme_booktabs(ft)
  if(length(foot)) ft<-flextable::add_footer_lines(ft,values=foot)
  flextable::set_caption(flextable::set_table_properties(ft,layout="autofit",width=1),caption=caption)
}

.mf_table_xlsx <- function(z,file,caption,foot) {
  .mf_need("openxlsx","Excel table export")
  wb<-openxlsx::createWorkbook(); nonfinite<-list()
  add <- function(nm,d) {
    if(!is.data.frame(d)||anyDuplicated(names(d))||any(vapply(d,function(v) is.list(v)||is.matrix(v)||inherits(v,c("formula","hyperlink")),logical(1)))) stop("Excel requires unique scalar columns.",call.=FALSE)
    if(nrow(d)>1048575L||ncol(d)>16384L) stop("Excel worksheet capacity exceeded.",call.=FALSE)
    # Excel has no IEEE infinity or NaN. Preserve their identities in a separate ledger.
    for(k in names(d)) if(is.numeric(d[[k]])) {
      ix<-which(!is.finite(d[[k]]))
      if(length(ix)) {
        nonfinite[[length(nonfinite)+1L]] <<- data.frame(sheet=nm,row=ix,column=k,value=as.character(d[[k]][ix]),stringsAsFactors=FALSE)
        d[[k]][ix]<-NA_real_
      }
    }
    openxlsx::addWorksheet(wb,nm)
    openxlsx::writeData(wb,nm,d,keepNA=FALSE,headerStyle=openxlsx::createStyle(textDecoration="bold",fgFill="#E7EDF3"))
    if(ncol(d)&&nrow(d)) {
      openxlsx::freezePane(wb,nm,firstRow=TRUE)
      # Retain stored numeric precision; format only display. Never turn P values into zero strings.
      jj<-which(vapply(d,is.numeric,logical(1)))
      if(length(jj)) openxlsx::addStyle(wb,nm,openxlsx::createStyle(numFmt="GENERAL"),rows=seq_len(nrow(d))+1L,cols=jj,gridExpand=TRUE,stack=TRUE)
    }
  }
  add("Results",z)
  add("Notes",data.frame(note=c(caption,foot,"Numeric nonfinite cells are blank; see CellStates when present. Excel numeric precision is limited to approximately 15 significant digits.")))
  full<-attr(z,"full_table",exact=TRUE)
  if(!is.null(full)) add("FullResults",full)
  src<-attr(z,"source_tables",exact=TRUE)
  if(is.null(src)) src<-list(result=if(is.null(full)) z else full)
  add("ResponseIndex",data.frame(index=seq_along(src),response=names(src)))
  source_meta<-list()
  for(i in seq_along(src)) {
    tag<-sprintf("%03d",i); x<-src[[i]]
    if(!identical(x,z)) add(paste0("Source_",tag),x)
    meta<-c(attr(x,"publication_provenance",exact=TRUE),attr(x,"inference",exact=TRUE))
    for(key in names(meta)) if(is.atomic(meta[[key]])&&length(meta[[key]])) source_meta[[length(source_meta)+1L]]<-data.frame(response=names(src)[i],field=key,value=paste(meta[[key]],collapse="; "),stringsAsFactors=FALSE)
    b<-attr(x,"bootstrap",exact=TRUE)
    if(is.list(b)&&is.data.frame(b$ledger)) add(paste0("Bootstrap_",tag),b$ledger)
    if(is.list(b)&&is.numeric(b$rates)) add(paste0("BootRates_",tag),data.frame(metric=names(b$rates),rate=unname(b$rates)))
    for(k in c("families","contrasts","means_link")) {
      a<-attr(x,k,exact=TRUE)
      if(is.data.frame(a)&&ncol(a)) add(paste0(k,"_",tag),a)
    }
  }
  if(length(source_meta)) add("Inference",do.call(rbind,source_meta))
  if(length(nonfinite)) {
    ledger<-do.call(rbind,nonfinite)
    # The row index is the data row, excluding the header. NA stays explicit.
    ledger$value[is.na(ledger$value)]<-"NA"
    if(nrow(ledger)>1048575L) stop("Excel cell-state ledger exceeds worksheet capacity.",call.=FALSE)
    openxlsx::addWorksheet(wb,"CellStates"); openxlsx::writeData(wb,"CellStates",ledger)
  }
  openxlsx::saveWorkbook(wb,file,overwrite=TRUE)
}

.mf_table_file <- function(z,format,file,overwrite,digits,caption,foot) {
  ext<-if(format=="word") "docx" else "xlsx"
  if(!is.character(file)||length(file)!=1L||is.na(file)||!nzchar(file)||!endsWith(tolower(file),paste0(".",ext))||!dir.exists(dirname(file))||dir.exists(file)) stop("Supply a valid .",ext," output path in an existing directory.",call.=FALSE)
  if(file.exists(file)&&!overwrite) stop("Output exists; set overwrite=TRUE explicitly.",call.=FALSE)
  tmp<-tempfile(pattern="mixedflow_",tmpdir=dirname(file),fileext=paste0(".",ext)); on.exit(unlink(tmp),add=TRUE)
  if(format=="excel") .mf_table_xlsx(z,tmp,caption,foot) else {
    .mf_need("officer","Word document export")
    if(ncol(z)>12L) stop("Word table exceeds 12 columns; select publication columns or use Excel.",call.=FALSE)
    doc<-officer::read_docx()
    doc<-flextable::body_add_flextable(doc,.mf_table_flex(z,digits,caption,foot))
    if(ncol(z)>7L) doc<-officer::body_set_default_section(doc,officer::prop_section(page_size=officer::page_size(orient="landscape")))
    print(doc,target=tmp)
  }
  if(!file.exists(tmp)||file.info(tmp)$size<=0) stop("Export did not produce a file.",call.=FALSE)
  if(!file.copy(tmp,file,overwrite=overwrite)) stop("Could not copy exported file to destination.",call.=FALSE)
  invisible(normalizePath(file,mustWork=TRUE))
}

# Journal display layer: combine estimate + interval in one column for
# rendered formats only. Numbers are copied, never recomputed; the
# data-frame output of mixed_table() keeps separate numeric columns.
.mf_table_journal <- function(z, digits) {
  d <- as.data.frame(z, check.names = FALSE)
  est <- intersect(c("estimate", "emmean", "response", "rate", "prob"),
                   names(d))
  lo <- intersect(c("conf.low", "lower.CL", "asymp.LCL", "lower"), names(d))
  hi <- intersect(c("conf.high", "upper.CL", "asymp.UCL", "upper"), names(d))
  if (!length(lo) || !length(hi)) {
    cand <- sub("[.]lower$", "", grep("[.]lower$", names(d), value = TRUE))
    cand <- cand[paste0(cand, ".upper") %in% names(d)]
    if (length(cand)) {
      pick <- if ("wald" %in% cand) "wald" else cand[1L]
      lo <- paste0(pick, ".lower"); hi <- paste0(pick, ".upper")
    }
  }
  if (length(est) == 1L && length(lo) == 1L && length(hi) == 1L &&
      is.numeric(d[[est]]) && is.numeric(d[[lo]]) && is.numeric(d[[hi]])) {
    fmt <- function(v) ifelse(is.finite(v),
                              formatC(v, format = "f", digits = digits),
                              "NA")
    d[["Estimate [CI]"]] <- sprintf("%s [%s; %s]", fmt(d[[est]]),
                                    fmt(d[[lo]]), fmt(d[[hi]]))
    keep <- setdiff(names(d), c(est, lo, hi))
    pos <- match(est, names(d))
    d <- d[, append(keep, "Estimate [CI]", after = pos - 1L), drop = FALSE]
  }
  for (k in setdiff(names(attributes(z)), c("names", "row.names", "class")))
    attr(d, k) <- attr(z, k, exact = TRUE)
  class(d) <- class(z)
  d
}
