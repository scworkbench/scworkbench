.produce_features <- function(readers,writers,params,context) {
 x<-readers$x();x$table$value<-x$table$value+params$delta
 writers$write_terminal_primitive('features',scworkbench::wb_prim_feature_table(x$table,'native_features'))
 writers$write_terminal_primitive('summary',scworkbench::wb_prim_obs_table(data.frame(value=sum(x$table$value)),'native_summary'))
}
