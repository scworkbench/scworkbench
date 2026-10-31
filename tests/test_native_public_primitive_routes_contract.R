# Core-owned generic primitive authority, delivery and lifetime conformance.
# Scientific arithmetic belongs only to the tiny public fixture packages.
test_native_relation_row_projection_contract <- function() {
  root<-tempfile('native_relation_projection_');b<-wb_init_bundle(root)
  on.exit({try(wb_close_bundle(b),silent=TRUE);unlink(root,recursive=TRUE)},add=TRUE)
  wb_define_cells(b,c('c3','c1','c2'))
  x<-wb_prim_relation_family(rep('k',3),c('c1','c3','c2'),
    value=c(10,20,30),weight=c(.1,.2,.3),distance=c(1,2,3))
  y<-.wb_operation_pack_v2_bind_inputs(b,list(x=x),c('c2','c1'))$x
  stopifnot(identical(y$cell_id,c('c2','c1')),identical(y$key,c('k','k')),
    identical(y$value,c(30,10)),identical(y$weight,c(.3,.1)),identical(y$distance,c(3,1)))
  TRUE
}

test_native_public_primitive_routes_contract <- function() {
  result<-wb_operation_pack_check('tests/fixtures/native-public-routes',
    level='contract',trusted=TRUE,lib.loc=.libPaths())
  cat(paste(result$diagnostics$contract,collapse='\n'),'\n')
  stopifnot(result$qualified,result$tests$executed==5L,
    result$tests$passed==5L,result$tests$failed==0L,result$tests$skipped==0L)
  TRUE
}

# The writer and promoter share this validator. Tuple comparison must not merge
# distinct delimiter-bearing keys; values/order remain untouched.
test_native_path_domain_validation_contract <- function() {
  good <- wb_prim_path_2d_family(c("a|1", "a", "a|1"), c(1L, 11L, 2L),
    c(0, 2, 3), c(3, 1, 0))
  stopifnot(isTRUE(.wb_path_2d_family_validate(good)))
  invalid <- rep(list(good), 5L)
  invalid[[1]]$point[3] <- good$point[1]
  invalid[[2]]$x[1] <- Inf
  invalid[[3]]$y <- good$y[-1]
  invalid[[4]]$key[1] <- NA_character_
  invalid[[5]]$point[1] <- 1.5
  for (bad in invalid) {
    rejected <- try(.wb_operation_pack_v2_writer_value(
      list(kind = "path_2d_family", name = "path"), bad), silent = TRUE)
    stopifnot(inherits(rejected, "try-error"))
  }
  TRUE
}
