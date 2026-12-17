#!/usr/bin/env Rscript
# SigRepo 1.2 feature demonstration
#
# Walks through what is new in SigRepo 1.2, one section per feature, against a
# local or staging stack:
#
#   1. faster getSignature() (SigRepo#261, server #175)
#   2. mergeDifexp(): several matrices plus one metadata table (SigRepo#283, #301)
#   3. mapOrthologs() (SigRepo#286)
#   4. compareSignatures(map_orthologs = TRUE) and ortholog_ambiguity (SigRepo#280, #305)
#   5. the phenotype rule on upload (SigRepo#291)
#   6. updateSignatureMetadata() (SigRepo#292)
#   7. mapMetabolites() (SigRepo#284)
#   8. pointers to the rest of 1.2
#
#   Rscript scripts/demo_sigrepo_1_2.R
#
# Sections 5 and 6 upload, edit and delete a demo signature, so the script
# refuses to run against sigrepo.org (production is read-only for signatures).
# The connection comes from the SIGREPO_TEST_* variables the test suites use,
# defaulting to the local stack (MySQL 127.0.0.1:3306, API 127.0.0.1:8020) and
# the deveditor fixture account from rebuild_local_db.R. To demo a SigRepo
# source checkout instead of the installed package, set SIGREPO_SOURCE to it.
#
# Needs SigRepo 1.2.0 or later, a stack with the gene_orthologs table loaded
# (mouse), and internet access for section 7 (MetaboAnalyst). The signature ids
# below come from the production replica that the local and staging stacks are
# seeded with; change them for another database. Each section catches its own
# errors, so one failing step does not stop the rest.

# ---- 0. Setup ---------------------------------------------------------------

# Refuse production before anything is loaded or connected.
env <- function(name, default) {
  value <- Sys.getenv(name, "")
  if (nzchar(value)) value else default
}
db_host <- env("SIGREPO_TEST_DB_HOST", "127.0.0.1")
api_host <- env("SIGREPO_TEST_API_HOST", "http://127.0.0.1")
if (grepl("sigrepo\\.org|142\\.93\\.67\\.157", paste(db_host, api_host), ignore.case = TRUE)) {
  stop("Refusing to run against production (", db_host, ", ", api_host, "): this demo writes signatures.")
}

source_dir <- Sys.getenv("SIGREPO_SOURCE", "")
if (nzchar(source_dir)) {
  suppressMessages(pkgload::load_all(path.expand(source_dir), quiet = TRUE))
} else {
  library(SigRepo)
}
if (utils::packageVersion("SigRepo") < "1.2.0") {
  stop("This demo needs SigRepo 1.2.0 or later; found ", utils::packageVersion("SigRepo"),
       ". Install from dev: remotes::install_github('montilab/SigRepo@dev'), or set SIGREPO_SOURCE.")
}

# Always name host and api_host: newConnHandler() defaults both to production.
conn <- SigRepo::newConnHandler(
  dbname = env("SIGREPO_TEST_DB_NAME", "sigrepo"),
  host = db_host,
  port = as.integer(env("SIGREPO_TEST_DB_PORT", "3306")),
  user = env("SIGREPO_TEST_DB_USER", "deveditor"),
  password = env("SIGREPO_TEST_DB_PASSWORD", "deveditor"),
  api_host = api_host,
  api_port = as.integer(env("SIGREPO_TEST_API_PORT", "8020"))
)

# Signatures used below (all public in the production replica).
fetch_ids <- c(35907, 36035, 35799, 36032, 35977, 35957, 39690, 39665, 36076, 35898)
merge_ids <- c(35957, 36035, 36076, 35959)  # AhR KD breast; three HNSCC drug vs DMSO
human_ids <- c(35907, 36035)                # TCGA LIHC aging; HNSCC HSC3 ICG001 vs DMSO
mouse_ids <- c(35799, 36032, 35977)         # 4MOSC1 VT104; HNSCC 4NQO SP2509; mammary LS9 vs LATS

section <- function(title) cat("\n", strrep("=", 78), "\n ", title, "\n", strrep("=", 78), "\n", sep = "")
note <- function(...) cat("  >", ..., "\n")
step <- function(title, code) {
  section(title)
  tryCatch(code, error = function(e) note("This section failed:", conditionMessage(e)))
  invisible(NULL)
}
quietly <- function(expr) suppressMessages(suppressWarnings(utils::capture.output(res <- expr)))
# Short labels so tables stay readable: "TCGA LIHC", "HNSCC_Hs_HSC3_ICG001" and so on.
short <- function(x) {
  x <- sub("_to_Homo_sapiens$", "", x)
  vapply(strsplit(x, "_"), function(p) paste(utils::head(p, 4), collapse = "_"), "")
}
fetch <- function(ids) {
  quietly(res <- SigRepo::getSignature(conn, signature_id = ids, verbose = FALSE))
  res
}

cat("SigRepo", as.character(utils::packageVersion("SigRepo")), "against", db_host, "and", api_host, "\n")

# ---- 1. Faster getSignature() (#261) -----------------------------------------
step("1. getSignature() is faster (#261)", {
  note("Requested ids are filtered in SQL, access and feature lookups run once per call,")
  note("and difexp tables come back as column JSON (format = 'columns' on /get_difexp).")
  t <- system.time(sigs <- fetch(fetch_ids))[["elapsed"]]
  note(sprintf("Fetched %d signatures with their difexp tables in %.2f s.", length(sigs), t))
  note("On the #261 benchmark set of ten signatures, 1.1 took 3.2 s and 1.2 takes 1.5 s.")
  print(data.frame(
    signature = names(sigs),
    organism = vapply(sigs, function(s) s$metadata$organism, ""),
    features = vapply(sigs, function(s) nrow(s$signature), 0L),
    difexp_rows = vapply(sigs, function(s) if (is.null(s$difexp)) 0L else nrow(s$difexp), 0L),
    row.names = NULL
  ))
})

# ---- 2. mergeDifexp(): several matrices plus metadata (#283, #301) -----------
step("2. mergeDifexp(): score and p-value matrices with one metadata table (#283, #301)", {
  merged <- suppressWarnings(SigRepo::mergeDifexp(
    conn_handler = conn, signature_ids = merge_ids,
    value_col = c("score", "p_value")
  ))
  note("names(merged):", paste(names(merged), collapse = ", "))
  note("names(merged$matrices):", paste(names(merged$matrices), collapse = ", "))
  note(sprintf("Each matrix is %d features x %d signatures, with identical dimnames: %s.",
               nrow(merged$matrices$score), ncol(merged$matrices$score),
               identical(dimnames(merged$matrices$score), dimnames(merged$matrices$p_value))))
  print(merged$metadata[, c("signature_id", "organism", "phenotype", "n_score", "n_p_value")])
  note("A feature listed on several probes takes its score AND p-value from the same row.")
  note("Signature by signature correlation of scores:")
  r <- stats::cor(merged$matrices$score, use = "pairwise.complete.obs")
  dimnames(r) <- list(short(rownames(r)), short(colnames(r)))
  print(round(r, 2))
  sig_genes <- rowSums(merged$matrices$p_value < 0.05, na.rm = TRUE)
  note(sprintf("%d features have p < 0.05 in at least two of the four signatures.", sum(sig_genes >= 2)))
})

# ---- 3. mapOrthologs() (#286) ------------------------------------------------
step("3. mapOrthologs(): mouse to human through the gene_orthologs table (#286)", {
  note("Any id type is recognised: UniProt, Ensembl, symbol and Entrez for mouse adiponectin.")
  print(SigRepo::mapOrthologs(conn, ids = c("Q60994", "ENSMUSG00000022878", "Adipoq", "11450", "notagene"),
                              from = "Mus musculus", verbose = FALSE)[, c("query", "query_type", "symbol", "ensembl", "support_n", "ambiguous")])
  note("An ambiguous gene: mouse Orm1 has two human orthologs. Both come back, ordered by support_n.")
  print(SigRepo::mapOrthologs(conn, ids = "Orm1", from = "Mus musculus", verbose = FALSE)[, c("query", "symbol", "support_n", "ambiguous")])
})

# ---- 4. Cross-species compare with ortholog handling (#280, #305) ------------
step("4. compareSignatures(map_orthologs = TRUE) and ortholog_ambiguity (#280, #305)", {
  human <- fetch(human_ids)
  mouse <- fetch(mouse_ids)
  run <- function(...) {
    msgs <- character()
    res <- withCallingHandlers(
      SigRepo::compareSignatures(conn_handler = conn, omic_signatures = human, omic_signatures2 = mouse,
                                 method = "overlap", ortholog_target = "Homo sapiens", verbose = TRUE, ...),
      message = function(m) { msgs <<- c(msgs, conditionMessage(m)); invokeRestart("muffleMessage") }
    )
    list(res = res, msgs = msgs)
  }
  plain <- run(map_orthologs = FALSE)
  note("Without mapping, mouse and human ids are compared as plain strings:")
  note(trimws(grep("more than one organism", plain$msgs, value = TRUE)))
  counts <- plain$res$comparisons[[1]]$counts
  dimnames(counts) <- list(short(rownames(counts)), short(colnames(counts)))
  print(counts)

  for (mode in c("best", "all")) {
    out <- run(map_orthologs = TRUE, ortholog_ambiguity = mode)
    note(sprintf("map_orthologs = TRUE, ortholog_ambiguity = '%s'%s:", mode, if (mode == "best") " (the default)" else ""))
    cat(paste0("    ", trimws(grep("features mapped to", out$msgs, value = TRUE))), sep = "\n")
    counts <- out$res$comparisons[[1]]$counts
    dimnames(counts) <- list(short(rownames(counts)), short(colnames(counts)))
    print(counts)
  }
  note("'all' copies a gene onto every paralog, so a signature can come out larger than it")
  note("went in; 'best' keeps the best supported ortholog; 'unique' keeps one to one pairs only.")
})

# ---- 5. The phenotype rule on upload (#291) ----------------------------------
demo_name <- paste0("demo_sigrepo_1_2_", format(Sys.time(), "%Y%m%d%H%M%S"))
demo_id <- NULL
suppressWarnings(utils::data("omic_signature_1", package = "SigRepo", envir = environment(), verbose = FALSE))
with_metadata <- function(sig, ...) {
  md <- sig$metadata
  changes <- list(...)
  md[names(changes)] <- changes
  OmicSignature::OmicSignature$new(metadata = md, signature = sig$signature, difexp = sig$difexp, print_message = FALSE)
}

step("5. Bi-directional uploads must name their groups: '<treatment> vs <control>' (#291)", {
  note("omic_signature_1 is bi-directional with groups:",
       paste(levels(factor(omic_signature_1$signature$group_label)), collapse = " / "))
  for (bad in c("Myc reduction", "WT vs MYC Reduce")) {
    attempt <- with_metadata(omic_signature_1, signature_name = demo_name, phenotype = bad)
    err <- tryCatch({ quietly(SigRepo::addSignature(conn, attempt, verbose = FALSE)); NULL },
                    error = function(e) conditionMessage(e))
    note(sprintf("phenotype = '%s' ->", bad), if (is.null(err)) "accepted (unexpected)" else "rejected:")
    if (!is.null(err)) cat(paste0("      ", strwrap(trimws(err), 90)), sep = "\n")
  }
  good <- with_metadata(omic_signature_1, signature_name = demo_name, phenotype = "MYC Reduce vs WT")
  quietly(demo_id <<- SigRepo::addSignature(conn, good, return_signature_id = TRUE, verbose = FALSE))
  note(sprintf("phenotype = 'MYC Reduce vs WT' -> uploaded as signature %s (%s).", demo_id, demo_name))
})

# ---- 6. updateSignatureMetadata() (#292) -------------------------------------
step("6. updateSignatureMetadata(): fix descriptive fields in place (#292)", {
  if (is.null(demo_id)) stop("no demo signature was uploaded in section 5")
  quietly(changed <- SigRepo::updateSignatureMetadata(
    conn, signature_id = demo_id,
    description = "Demo signature for the SigRepo 1.2 walkthrough; safe to delete.",
    keywords = c("demo", "MYC", "liver"),
    year = 2026,
    verbose = FALSE
  ))
  note("One row of before and after values comes back invisibly:")
  print(t(changed))
  after <- fetch(demo_id)[[1]]$metadata
  note("Read back:", sprintf("description = '%s'; keywords = %s; year = %s",
                             after$description, paste(after$keywords, collapse = ", "), after$year))
  note("Features, difexp, name, organism, owner, visibility and the hash key are untouched.")
})

# Clean up the demo signature, whatever happened above.
if (!is.null(demo_id)) {
  quietly(SigRepo::deleteSignature(conn, signature_id = demo_id, verbose = FALSE))
  note(sprintf("Deleted demo signature %s.", demo_id))
}

# ---- 7. mapMetabolites() (#284) ----------------------------------------------
step("7. mapMetabolites(): metabolite names to HMDB, KEGG, PubChem, ChEBI (#284)", {
  note("Uses MetaboAnalyst's public compound mapping service (needs internet; no login).")
  hits <- SigRepo::mapMetabolites(c("glucose", "lactate", "citric acid", "not a metabolite"), from = "name")
  print(hits)
})

# ---- 8. Also in 1.2 ----------------------------------------------------------
section("8. Also in 1.2, outside this script")
note("vignette('compare-tutorial', package = 'SigRepo'): a guided tour of compareSignatures() (#268).")
note("Server: schema migration runner (scripts/migrate.sh, #151); /features/orthologs routes (#167);")
note("Shiny Annotate and Compare show their collapsing steps (#168); a signature page with sign in")
note("(#170); the Others field as labelled rows (#172); /get_difexp?format=columns (#175).")
note("Breaking changes to remember: mergeDifexp() returns list(matrices, metadata), and uploads")
note("enforce the phenotype rule. See NEWS.md and the 1.2 checklist (montilab/SigRepo#304).")
cat("\nDone.\n")
