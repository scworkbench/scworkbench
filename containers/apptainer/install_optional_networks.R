# Packaging only: exact optional source install, no activation or scientific dispatch.
args<-commandArgs(TRUE)
if(length(args)!=4L)stop('usage: install_optional_networks.R CORE_SOURCE NETWORKS_SOURCE R_LIBRARY RECEIPT_PATH')
core<-normalizePath(args[1L],mustWork=TRUE);source<-normalizePath(args[2L],mustWork=TRUE)
lib<-normalizePath(args[3L],mustWork=TRUE);receipt_path<-args[4L]
lock<-jsonlite::read_json(file.path(core,'containers/apptainer/optional_networks.json'))
git<-function(arguments) {
  x<-system2('git',c('-C',shQuote(source),arguments),stdout=TRUE,stderr=TRUE)
  if(!is.null(attr(x,'status'))&&attr(x,'status')!=0L)stop('Optional source Git verification failed')
  x
}
stopifnot(identical(git(c('rev-parse','HEAD')),lock$source_commit),length(git(c('status','--porcelain')))==0L,
  identical(digest::digest(file=file.path(source,'inst/scworkbench/operation-pack.json'),algo='sha256'),lock$manifest_source_sha256))
archive<-paste0(receipt_path,'.source.tar')
status<-system2('git',c('-C',shQuote(source),'archive','--format=tar',paste0('--output=',shQuote(archive)),lock$source_commit))
stopifnot(status==0L,identical(digest::digest(file=archive,algo='sha256'),lock$source_git_archive_sha256))
.libPaths(c(lib,.libPaths()));library(scworkbench)
stopifnot(nrow(wb_operation_packs())==0L,length(wb_list_ops())==5L,
  utils::packageVersion('igraph')>=lock$minimum_igraph_version)
log<-paste0(receipt_path,'.install.log')
status<-system2(file.path(R.home('bin'),'R'),c('CMD','INSTALL',paste0('--library=',shQuote(lib)),shQuote(source)),stdout=log,stderr=log)
writeLines(as.character(status),paste0(receipt_path,'.install.exit'))
if(status!=0L)stop('Optional Networks install failed; see ',log)
verified<-wb_operation_pack_validate(lock$package,lib.loc=lib);identity<-verified$identity
stopifnot(identity$namespace==lock$namespace,identity$package$version==lock$version,
  identity$manifest_source_identity$sha256==lock$manifest_source_sha256,
  identity$manifest_sha256==lock$manifest_sha256,length(verified$operations)==lock$operation_count,
  nrow(wb_operation_packs())==0L,length(wb_list_ops())==5L)
sys.source(system.file('standard_profile','activate.R',package='scworkbench',lib.loc=lib),envir=.GlobalEnv)
receipt<-list(schema_version='scworkbench.optional_pack.installation_receipt.v1',source_lock=lock,
  core_source_commit=unname(system2('git',c('-C',shQuote(core),'rev-parse','HEAD'),stdout=TRUE)),
  core_version=as.character(packageVersion('scworkbench')),installed_path=find.package(lock$package,lib.loc=lib),
  identity=identity,operations=unname(as.list(verified$operations)),activated=FALSE,
  dependencies=lapply(c('igraph','Matrix'),function(p)list(package=p,version=as.character(packageVersion(p)),
    installed_path=find.package(p),installed_tree_sha256=.scwb_profile_tree_sha256(find.package(p)))))
temporary<-paste0(receipt_path,'.tmp');jsonlite::write_json(receipt,temporary,auto_unbox=TRUE,pretty=TRUE)
stopifnot(file.rename(temporary,receipt_path))
cat('OPTIONAL_NETWORKS_INSTALL_OK source=',lock$source_commit,' operations=',lock$operation_count,' activated=0\n',sep='')
