.inspect <- function(readers,writers,params,context) {
 h<-context$inputs$reference$cells;q<-context$inputs$query$cells
 stopifnot(!length(intersect(h,q)))
 x<-readers$reference(keys='v',cells=rev(h));y<-readers$query(keys='v',cells=q)
 stopifnot(identical(x$cell_id,rev(h)),identical(y$cell_id,q))
 writers$write_terminal_primitive('summary',scworkbench::wb_prim_obs_table(data.frame(n_reference=length(h),n_query=length(q),total=sum(x$value)), 'reference_family_evidence','generic'))
}
.selected <- .inspect
.emit <- function(readers,writers,params,context) {
 .inspect(readers,writers,params,context)
 h<-context$inputs$reference$cells;x<-readers$reference(keys='v',cells=h)
 writers$write_terminal_primitive('copy',scworkbench::wb_prim_cell_vector_family('v',h,matrix(x$value,1L),row_order='key_major'))
}
.foreign <- function(readers,writers,params,context)readers$reference(keys='v',cells='foreign')
.selected_view <- function(readers,writers,params,context){
 x<-readers$reference(keys='v',cells=context$inputs$reference$cells);y<-readers$query()
 writers$write_terminal_primitive('summary',scworkbench::wb_prim_obs_table(data.frame(n_reference=length(x$cell_id),n_query=length(y$cell_id),total=sum(x$value)), 'reference_family_evidence','generic'))
}
register_operation_pack <- function()scworkbench::wb_operation_pack_register(system.file('scworkbench','operation-pack.json',package='scwbReferenceFamilyTest'),list(`referencefamilytest::inspect`=.inspect,`referencefamilytest::selected`=.selected,`referencefamilytest::emit`=.emit,`referencefamilytest::foreign`=.foreign,`referencefamilytest::selected_view`=.selected_view))
