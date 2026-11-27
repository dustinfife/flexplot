# Export existing public R datasets as typed, data-only jamovi library examples.
# Run from the repository root; no testing fixtures or newly simulated rows.
.libPaths(c(.libPaths(), "/Applications/jamovi.app/Contents/Resources/modules/base/R"))
root = normalizePath(".")
source_data = function(name) {
  environment = new.env(parent=emptyenv())
  load(file.path(root,"data",paste0(name,".rda")),environment)
  environment[[name]]
}
income = source_data("income")
income$group = factor(income$group,levels=c("control","mo money","wealth building"))
income$graduate = factor(income$graduate,levels=c("hs graduate","college graduate"))
schools = source_data("math")
schools$School = factor(schools$School,levels=sort(unique(schools$School)))
# The existing math dataset matches nlme MathAchieve, including school SES.
reference = new.env();utils::data("MathAchieve",package="nlme",envir=reference)
stopifnot(all(vapply(names(schools),function(name)
  identical(as.character(schools[[name]]),as.character(reference$MathAchieve[[name]])),logical(1))))
examples = list(`income-training`=income,`school-mathematics`=schools)
descriptions = list(
  `income-training`=c(stats_skills="Simulated statistics knowledge score",
    group="Simulated training group",graduate="Simulated education category; binomial success: college graduate",
    hours="Simulated weekly hours; includes an implausible negative value retained from the teaching data",
    income_before="Simulated income before training",income_after="Simulated income after training"),
  `school-mathematics`=c(School="School code; nominal cluster identifier, not a continuous predictor",
    Minority="Minority category as recorded in nlme MathAchieve",Sex="Sex category as recorded in nlme MathAchieve",
    SES="Student socioeconomic status",MathAch="Mathematics achievement score",MEANSES="School mean socioeconomic status"))
write_example = function(data,path,labels) {
  for (name in names(data)) {
    attr(data[[name]],"jmv-desc") = unname(labels[name])
    if (is.numeric(data[[name]])) {
      attr(data[[name]],"type") = "number"
      attr(data[[name]],"dataType") = "Decimal"
    }
  }
  jmvReadWrite::write_omv(data,path,frcWrt=TRUE)
  metadata = jsonlite::fromJSON(paste(readLines(unz(path,"metadata.json"),warn=FALSE),collapse="\n"),simplifyVector=FALSE)
  for (i in seq_along(data)) if (is.numeric(data[[i]])) {
    metadata$dataSet$fields[[i]]$dataType = "Decimal"
    metadata$dataSet$fields[[i]]$measureType = "Continuous"
  }
  work = tempfile("library-example-");dir.create(work)
  on.exit(unlink(work,recursive=TRUE),add=TRUE)
  jsonlite::write_json(metadata,file.path(work,"metadata.json"),auto_unbox=TRUE,null="null",digits=NA)
  old = setwd(work);on.exit(setwd(old),add=TRUE,after=FALSE)
  stopifnot(utils::zip(path,"metadata.json",flags="-q")==0L)
}
write = "--write" %in% commandArgs(TRUE)
for (name in names(examples)) {
  path = file.path(root,"data",paste0(name,".omv"))
  if(write)write_example(examples[[name]],path,descriptions[[name]])
  restored = jmvReadWrite::read_omv(path)
  expected = examples[[name]]
  stopifnot(identical(names(restored),names(expected)),nrow(restored)==nrow(expected))
  for (column in names(expected)) {
    stopifnot(identical(is.na(restored[[column]]),is.na(expected[[column]])))
    if (is.factor(expected[[column]])) stopifnot(
      identical(as.character(restored[[column]]),as.character(expected[[column]])),
      identical(levels(restored[[column]]),levels(expected[[column]]))) else
      stopifnot(isTRUE(all.equal(as.numeric(restored[[column]]),expected[[column]],check.attributes=FALSE)))
  }
  metadata = jsonlite::fromJSON(paste(readLines(unz(path,"metadata.json"),warn=FALSE),collapse="\n"),simplifyVector=FALSE)
  for (i in seq_along(expected)) {
    field=metadata$dataSet$fields[[i]]
    stopifnot(identical(field$measureType,if(is.factor(expected[[i]])) "Nominal" else "Continuous"),
      identical(field$description,unname(descriptions[[name]][i])))
    if(is.numeric(expected[[i]])) stopifnot(field$dataType=="Decimal",field$type=="number")
  }
  cat(name,":",nrow(restored),"rows,",ncol(restored),"variables,",sum(is.na(restored)),"missing cells; typed round-trip PASS\n")
}
