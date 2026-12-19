#' Find later retained results relevant to current decisions
#'
#' Compares direct evidence with later commits of the same operation, output,
#' primitive and nonempty set of named input entities. Parameters may differ.
#' These candidates are advisory. A preserved branch is excluded only for
#' the specific decision and pair of entities reviewed.
#' @param bundle Open bundle.
#' @return Data frame with decision ID, evidence label, original and candidate
#' result keys and operation. No result payloads are read.
#' @export
wb_decision_candidates <- function(bundle) {
  .wb_assert(inherits(bundle,"scworkbench_bundle"), "Expected an open bundle.")
  empty <- data.frame(capsule_id=character(), evidence=character(), original=character(),
                      candidate=character(), operation=character())
  con <- bundle$con
  if (!.wb_table_exists(con, "analysis_capsules") ||
      !.wb_table_exists(con, "prov_run_entity_bindings") ||
      !nrow(DBI::dbGetQuery(con, "SELECT 1 FROM analysis_capsules WHERE family_hint='decision_note' LIMIT 1")))
    return(empty)
  # Trace each unchanged binding separately so revising one input does not
  # clear outstanding reviews or branch choices on the others.
  # Commit timestamps have second precision. Include ties with registration
  # conservatively, but never compare siblings in the same commit.
  DBI::dbGetQuery(con, "
    WITH RECURSIVE lineage(current_id, ancestor, kind, id) AS (
      SELECT d.capsule_id,d.capsule_id,i.entity_kind,i.entity_id
      FROM analysis_capsules d JOIN analysis_capsule_inputs i USING(capsule_id)
      WHERE d.family_hint='decision_note'
        AND NOT EXISTS (SELECT 1 FROM analysis_capsule_relationships r
          WHERE r.related_capsule_id=d.capsule_id AND r.relationship_type='supersedes')
      UNION
      SELECT l.current_id, r.related_capsule_id, l.kind, l.id
      FROM lineage l JOIN analysis_capsule_relationships r ON r.capsule_id=l.ancestor
      JOIN analysis_capsule_inputs i ON i.capsule_id=r.related_capsule_id
        AND i.entity_kind=l.kind AND i.entity_id=l.id
      WHERE r.relationship_type='supersedes'
    ), outputs AS (
      SELECT b.snapshot_id, b.run_id, b.commit_id, c.created_at, r.op_name,
             b.entity_kind, b.entity_id, o.primitive_kind, o.output_name,
             b.snapshot_id || '/' || b.run_id || '/' || o.output_name AS result_key
      FROM prov_run_entity_bindings b
      JOIN prov_commits c USING(commit_id)
      JOIN prov_runs r USING(snapshot_id,run_id)
      JOIN prov_run_outputs o ON o.snapshot_id=b.snapshot_id AND o.run_id=b.run_id
        AND o.output_name=b.binding_name
      WHERE b.direction='output' AND c.state='complete'
        AND ((o.artifact_id IS NOT NULL AND b.entity_kind='artifact' AND b.entity_id=o.artifact_id)
          OR (o.artifact_id IS NULL AND b.entity_kind IN ('space','matrix')))
    ), inputs AS (
      SELECT snapshot_id,run_id,binding_name,entity_kind,entity_id
      FROM prov_run_entity_bindings WHERE direction='input'
    )
    SELECT DISTINCT d.capsule_id, i.input_name AS evidence, a.result_key AS original,
           b.result_key AS candidate, a.op_name AS operation
    FROM analysis_capsules d
    JOIN analysis_capsule_inputs i USING(capsule_id)
    JOIN outputs a ON a.entity_kind=i.entity_kind AND a.entity_id=i.entity_id
    JOIN outputs b ON b.op_name=a.op_name AND b.output_name=a.output_name
      AND b.primitive_kind=a.primitive_kind AND b.entity_kind=a.entity_kind
      AND b.entity_id<>a.entity_id AND b.commit_id<>a.commit_id
    WHERE EXISTS (SELECT 1 FROM lineage l JOIN analysis_capsules parent ON parent.capsule_id=l.ancestor
        WHERE l.current_id=d.capsule_id AND l.kind=i.entity_kind AND l.id=i.entity_id
          AND substr(b.created_at,1,19)>=substr(parent.registered_at,1,19))
      AND NOT EXISTS (SELECT 1 FROM analysis_capsule_inputs j WHERE j.capsule_id=d.capsule_id
        AND j.entity_kind=b.entity_kind AND j.entity_id=b.entity_id)
      AND NOT EXISTS (SELECT 1 FROM analysis_capsule_relationships r
        JOIN analysis_capsule_inputs x USING(capsule_id)
        JOIN analysis_capsule_inputs y USING(capsule_id)
        JOIN lineage l ON l.ancestor=r.related_capsule_id AND l.current_id=d.capsule_id
          AND l.kind=a.entity_kind AND l.id=a.entity_id
        WHERE r.relationship_type='preserves'
          AND x.input_name='original' AND x.entity_kind=a.entity_kind AND x.entity_id=a.entity_id
          AND y.input_name='candidate' AND y.entity_kind=b.entity_kind AND y.entity_id=b.entity_id)
      AND EXISTS (SELECT 1 FROM inputs WHERE snapshot_id=a.snapshot_id AND run_id=a.run_id)
      AND NOT EXISTS (
        SELECT binding_name,entity_kind,entity_id FROM inputs WHERE snapshot_id=a.snapshot_id AND run_id=a.run_id
        EXCEPT
        SELECT binding_name,entity_kind,entity_id FROM inputs WHERE snapshot_id=b.snapshot_id AND run_id=b.run_id)
      AND NOT EXISTS (
        SELECT binding_name,entity_kind,entity_id FROM inputs WHERE snapshot_id=b.snapshot_id AND run_id=b.run_id
        EXCEPT
        SELECT binding_name,entity_kind,entity_id FROM inputs WHERE snapshot_id=a.snapshot_id AND run_id=a.run_id)
    ORDER BY d.capsule_id, evidence, candidate")
}
