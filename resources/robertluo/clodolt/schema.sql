-- CloDolt schema: the graph, stored. See docs/data-model.md, Tables.
-- Statements are separated by a line holding only ";". Each creates a table
-- if it is missing, so running the schema again adds new tables only; it runs
-- with foreign key checks off, since vars and units refer to each other.
-- Ids are UUIDs as text; pos columns are fractional index keys
-- (robertluo.clodolt.order), compared in binary collation.

CREATE TABLE IF NOT EXISTS namespaces (
  ns_id    CHAR(36)     NOT NULL PRIMARY KEY,
  name     VARCHAR(512) NOT NULL,
  external BOOLEAN      NOT NULL,
  UNIQUE KEY namespaces_name (name)
)
;
CREATE TABLE IF NOT EXISTS vars (
  var_id   CHAR(36)     NOT NULL PRIMARY KEY,
  ns_id    CHAR(36)     NOT NULL,
  name     VARCHAR(512) NOT NULL,
  macro    BOOLEAN      NOT NULL,
  external BOOLEAN      NOT NULL,
  unit_id  CHAR(36)     NULL,     -- the unit defining it; NULL for external vars
  UNIQUE KEY vars_name (ns_id, name),
  FOREIGN KEY (ns_id) REFERENCES namespaces (ns_id),
  FOREIGN KEY (unit_id) REFERENCES units (unit_id)
)
;
CREATE TABLE IF NOT EXISTS files (
  file_id CHAR(36)     NOT NULL PRIMARY KEY,
  path    VARCHAR(512) NOT NULL,
  dialect VARCHAR(8)   NULL,     -- clj cljs cljc edn
  ns_id   CHAR(36)     NULL,
  UNIQUE KEY files_path (path),
  FOREIGN KEY (ns_id) REFERENCES namespaces (ns_id)
)
;
CREATE TABLE IF NOT EXISTS units (
  unit_id CHAR(36)    NOT NULL PRIMARY KEY,
  file_id CHAR(36)    NOT NULL,
  pos     VARCHAR(64) COLLATE utf8mb4_0900_bin NULL,  -- NULL: a side of a conflict
  kind    VARCHAR(8)  NOT NULL,  -- head ns def method extend
  var_id  CHAR(36)    NULL,      -- the var it defines, or a method/extend's target
  ns_id   CHAR(36)    NULL,      -- the namespace an ns unit defines
  anchor  INT         NULL,      -- index of the anchor among the unit's items
  UNIQUE KEY units_pos (file_id, pos),
  FOREIGN KEY (file_id) REFERENCES files (file_id),
  FOREIGN KEY (var_id) REFERENCES vars (var_id),
  FOREIGN KEY (ns_id) REFERENCES namespaces (ns_id)
)
;
CREATE TABLE IF NOT EXISTS nodes (
  unit_id       CHAR(36)    NOT NULL,
  node_id       INT         NOT NULL,  -- tree order within the unit
  parent_id     INT         NULL,      -- NULL: a top-level item of the unit
  pos           VARCHAR(64) COLLATE utf8mb4_0900_bin NOT NULL,
  tag           VARCHAR(32) NOT NULL,
  value         LONGTEXT    NULL,      -- literal leaves, text segments, comments
  ns            VARCHAR(512) NULL,     -- lexical parts of literal symbols/keywords,
  name          VARCHAR(512) NULL,     -- and the name of an ::alias/k edge
  auto_resolved BOOLEAN     NOT NULL DEFAULT FALSE,
  role          VARCHAR(16) NULL,      -- definition reference
  target_var_id CHAR(36)    NULL,
  target_ns_id  CHAR(36)    NULL,
  spelling      VARCHAR(16) NULL,      -- alias refer qualified same-ns core
  resolved_by   VARCHAR(16) NULL,      -- static expansion (for references)
  trailing_comment BOOLEAN  NOT NULL DEFAULT FALSE,  -- a comment that ends a code line
  PRIMARY KEY (unit_id, node_id),
  KEY nodes_target_var (target_var_id),
  KEY nodes_target_ns (target_ns_id),
  KEY nodes_name (name),
  FOREIGN KEY (unit_id) REFERENCES units (unit_id),
  FOREIGN KEY (unit_id, parent_id) REFERENCES nodes (unit_id, node_id),
  FOREIGN KEY (target_var_id) REFERENCES vars (var_id),
  FOREIGN KEY (target_ns_id) REFERENCES namespaces (ns_id)
)
;
-- vars a definition node defines besides its own (a record's ->R, map->R)
CREATE TABLE IF NOT EXISTS derived_vars (
  unit_id CHAR(36)    NOT NULL,
  node_id INT         NOT NULL,
  pos     VARCHAR(64) COLLATE utf8mb4_0900_bin NOT NULL,
  var_id  CHAR(36)    NOT NULL,
  PRIMARY KEY (unit_id, node_id, pos),
  FOREIGN KEY (unit_id, node_id) REFERENCES nodes (unit_id, node_id),
  FOREIGN KEY (var_id) REFERENCES vars (var_id)
)
;
-- a namespace's :require entries, in order: an edge to a namespace, or a
-- libspec kept literal (its syntax as EDN)
CREATE TABLE IF NOT EXISTS requires (
  ns_id        CHAR(36)    NOT NULL,
  pos          VARCHAR(64) COLLATE utf8mb4_0900_bin NOT NULL,
  target_ns_id CHAR(36)    NULL,      -- NULL for a literal entry
  alias        VARCHAR(512) NULL,
  alias_kind   VARCHAR(16) NULL,      -- as as-alias
  refer_all    BOOLEAN     NOT NULL DEFAULT FALSE,
  extra        LONGTEXT    NULL,      -- other options, syntax as EDN
  origin       VARCHAR(16) NULL,      -- derived explicit
  literal      LONGTEXT    NULL,      -- a literal entry's syntax, as EDN
  PRIMARY KEY (ns_id, pos),
  UNIQUE KEY requires_target (ns_id, target_ns_id),
  FOREIGN KEY (ns_id) REFERENCES namespaces (ns_id),
  FOREIGN KEY (target_ns_id) REFERENCES namespaces (ns_id)
)
;
-- the names a require edge refers: a var, or a name that names no known var
CREATE TABLE IF NOT EXISTS require_refers (
  ns_id        CHAR(36)    NOT NULL,
  target_ns_id CHAR(36)    NOT NULL,
  pos          VARCHAR(64) COLLATE utf8mb4_0900_bin NOT NULL,
  var_id       CHAR(36)    NULL,
  name         VARCHAR(512) NULL,
  PRIMARY KEY (ns_id, target_ns_id, pos),
  FOREIGN KEY (ns_id, target_ns_id) REFERENCES requires (ns_id, target_ns_id),
  FOREIGN KEY (var_id) REFERENCES vars (var_id)
)
;
-- macros a unit was expanded through (macro expansion, step 5)
CREATE TABLE IF NOT EXISTS unit_macros (
  unit_id CHAR(36) NOT NULL,
  var_id  CHAR(36) NOT NULL,
  PRIMARY KEY (unit_id, var_id),
  FOREIGN KEY (unit_id) REFERENCES units (unit_id),
  FOREIGN KEY (var_id) REFERENCES vars (var_id)
)
;
-- the project's other files, whole: resources, docs, build files
CREATE TABLE IF NOT EXISTS assets (
  path       VARCHAR(512) NOT NULL PRIMARY KEY,
  content    LONGBLOB     NOT NULL,
  executable BOOLEAN      NOT NULL DEFAULT FALSE
)
;
-- conflicts recorded by a merge, until resolved (see Diff and merge)
CREATE TABLE IF NOT EXISTS conflicts (
  conflict_id CHAR(36)     NOT NULL PRIMARY KEY,
  kind        VARCHAR(16)  NOT NULL,  -- unit rename name-clash asset
  unit_id     CHAR(36)     NULL,      -- the unit in conflict
  var_id      CHAR(36)     NULL,      -- the var renamed twice, or renamed for a clash
  path        VARCHAR(512) NULL,      -- the asset in conflict
  ours        VARCHAR(256) NOT NULL,  -- the branch merged into
  theirs      VARCHAR(256) NOT NULL,  -- the branch merged
  detail      LONGTEXT     NULL,      -- EDN: the names in a rename or a clash
  FOREIGN KEY (unit_id) REFERENCES units (unit_id),
  FOREIGN KEY (var_id) REFERENCES vars (var_id)
)
;
-- the versions of a unit in conflict: base, ours, theirs; NULL when deleted
CREATE TABLE IF NOT EXISTS conflict_sides (
  conflict_id CHAR(36)   NOT NULL,
  side        VARCHAR(8) NOT NULL,
  unit_id     CHAR(36)   NULL,
  PRIMARY KEY (conflict_id, side),
  FOREIGN KEY (conflict_id) REFERENCES conflicts (conflict_id),
  FOREIGN KEY (unit_id) REFERENCES units (unit_id)
)
