# Permutes the synthetic NFI plot IDs.

root_dir <- local({
  is_root <- function(d) file.exists(file.path(d, "R", "helpers_paths.R"))
  d <- normalizePath(Sys.getenv("OPTBUCK_ROOT", unset = getwd()), winslash = "/", mustWork = FALSE)
  while (!is_root(d) && dirname(d) != d) d <- dirname(d)
  if (!is_root(d)) stop("Cannot locate the project root.", call. = FALSE)
  d
})
suppressPackageStartupMessages(library(arrow))
gh <- file.path(root_dir, "inst", "extdata", "nfi")
f_tree <- file.path(gh, "nfi_tree_plot_stratum_ready_github.parquet")
f_plot <- file.path(gh, "nfi_plots_github.parquet")
priv <- "C:/optbuck_private"; map_file <- file.path(priv, "nfi_plot_id_map.rds")
if (file.exists(map_file)) stop("Already permuted (", map_file, " exists).", call. = FALSE)
bak <- file.path(priv, "nfi_original_before_plot_permutation"); dir.create(bak, showWarnings = FALSE, recursive = TRUE)
stopifnot(file.copy(c(f_tree, f_plot), bak, overwrite = FALSE))

trees <- as.data.frame(read_parquet(f_tree)); plots <- as.data.frame(read_parquet(f_plot))
ids <- sort(unique(c(trees$plot_id_github, plots$plot_id_github)))
stopifnot(all(trees$plot_id_github %in% ids), all(grepl("^P[0-9]{6}$", ids)))
set.seed(20261105)
new <- sprintf("P%06d", sample.int(length(ids)))
map <- data.frame(plot_old = ids, plot_new = new, stringsAsFactors = FALSE)
trees$plot_id_github <- map$plot_new[match(trees$plot_id_github, map$plot_old)]
plots$plot_id_github <- map$plot_new[match(plots$plot_id_github, map$plot_old)]
trees <- trees[order(trees$plot_id_github, trees$treid), , drop = FALSE]; rownames(trees) <- NULL
plots <- plots[order(plots$plot_id_github), , drop = FALSE]; rownames(plots) <- NULL
saveRDS(map, map_file)
write_parquet(trees, f_tree); write_parquet(plots, f_plot)
cat(sprintf("%d plots relabelled; trees %d, plots %d. Map: %s (private)\n", length(ids), nrow(trees), nrow(plots), map_file))
cat("Rebuild the taper cache next: optBuck::build_nfi_cache()\n")
