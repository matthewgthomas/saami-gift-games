scripts <- c("01_prepare_data.R", "02_strand_srm_sbm.R", "03_bison.R", "04_specification_curves.R", "05_build_report.R")
skip_models <- identical(Sys.getenv("SAAMI_SKIP_MODEL_REFIT", "0"), "1")
if (skip_models) scripts <- scripts[!scripts %in% c("02_strand_srm_sbm.R", "03_bison.R")]
for (script in scripts) {
  message("Running ", script)
  source(file.path("reanalysis-2026", "R", script), local = new.env(parent = globalenv()))
}

plugin_candidates <- Sys.glob(file.path(Sys.getenv("HOME"), ".codex", "plugins", "cache", "openai-curated-remote", "data-analytics", "*"))
plugin_candidates <- plugin_candidates[file.exists(file.path(plugin_candidates, "skills", "build-report", "scripts", "deliver_portable_artifact.mjs"))]
if (length(plugin_candidates)) {
  plugin_root <- tail(sort(plugin_candidates), 1)
  status <- system2("node", c(
    file.path(plugin_root, "skills", "build-report", "scripts", "deliver_portable_artifact.mjs"),
    "--input", file.path("reanalysis-2026", "artifact.json"),
    "--output", file.path("reanalysis-2026", "report.html")
  ))
  if (status != 0) stop("Portable HTML report packaging failed.")
} else {
  warning("Data Analytics portable report builder not found; artifact.json is ready for packaging.")
}
