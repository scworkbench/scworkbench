# Focused guard on the installed core. Runs only with synthetic owned data.
get_core <- function(name) getFromNamespace(paste0(".wb_",name),"scworkbench")
canonical <- get_core("operation_pack_canonical_json")
describe_vector <- get_core("operation_pack_v2_input_descriptor")
describe_matrix <- get_core("operation_pack_v5_matrix_input_descriptor")
make_table <- scworkbench::wb_prim_obs_table
hash_table <- get_core("prov_table_content_sha256")
measure <- function(n, reverse=FALSE, mutate=FALSE) {
  ids <- sprintf("guard-cell-%08d",seq_len(n))
  if (reverse) ids <- rev(ids)
  values <- rep(c(1,2),n/2)
  if (mutate) values[1] <- 5
  lab <- scworkbench::wb_prim_cell_vector(setNames(values,ids))
  metadata <- make_table(data.frame(cell=ids,count=values))
  matrix <- scworkbench::wb_prim_matrix_values(rbind(values,values),
    c("guard-feature-1","guard-feature-2"),ids)
  dir <- tempfile()
  dir.create(dir)
  on.exit(unlink(dir,recursive=TRUE))
  vec <- describe_vector("lab",lab,list(kind="cell_vector",alignment="cell"))
  mat <- describe_matrix(NULL,"counts",matrix,list(alignment="cell"),dir)
  # This is the general provenance envelope with symbolic inputs, not an
  # object promotion descriptor (legacy row_order has its own format).
  prov <- get_core("prov_json")(list(run_id="r",op_name="probe",
    created_at="2026-01-01",inputs=list(x=metadata,y=lab),
    params=list(seed=4L)),list(parent="artifact-1"),output_name="labels")
  fields <- list(vector=canonical(vec),matrix=canonical(mat),summary=as.character(prov))
  list(bytes=vapply(fields,nchar,integer(1),type="bytes"),
       inline=any(vapply(fields,function(x)any(vapply(c("guard-cell-","guard-feature-"),
          grepl,logical(1),x=x,fixed=TRUE)),logical(1))),
       values=c(vec$descriptor$content_identity$sha256,mat$descriptor$content_identity$sha256,
         hash_table(metadata)),
       axes=c(vec$descriptor$cell_order_identity$sha256,mat$descriptor$cell_order_identity$sha256))
}
small <- measure(16L)
large <- measure(4096L)
reordered <- measure(16L,reverse=TRUE)
changed <- measure(16L,mutate=TRUE)
print(rbind(small=small$bytes,large=large$bytes))
stopifnot(!small$inline,!large$inline,all(large$bytes<=small$bytes+128L),
          all(large$bytes<4096L),length(small$values)==3L,length(small$axes)==2L,
          all(nchar(c(small$axes,small$values))==64L),
          all(small$axes!=reordered$axes),identical(small$axes,changed$axes),
          all(small$values!=changed$values),all(small$values!=reordered$values))
# Same sequence, different physical types must remain distinguishable.
stopifnot(!identical(hash_table(make_table(data.frame(v=c(1L,NA_integer_)))),
                     hash_table(make_table(data.frame(v=c(1,NA_real_))))),
          !identical(hash_table(make_table(data.frame(v=c("NA","")))),
                     hash_table(make_table(data.frame(v=c(NA_character_,""))))))
cat("PASS compact descriptors and ordering, value, type and missingness sensitivity\n")
