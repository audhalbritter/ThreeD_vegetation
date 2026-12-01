# manuscript

manuscript_plan <- list(

  tar_target(
    name = manuscript_stat_files,
    command = c(
      "manuscript/title_page.qmd",
      "manuscript/abstract.qmd",
      "manuscript/introduction.qmd",
      "manuscript/methods.qmd",
      "manuscript/SEM_output.qmd",
      "manuscript/discussion.qmd",
      "manuscript/figures_main.qmd"
    ),
    format = "file"
  ),

  tar_target(
    name = manuscript_stats,
    command = {
      source("R/functions/manuscript_stats.R", local = TRUE)
      # Objects referenced by manuscript inline code / setup chunks
      list(
        summer_site_temp_diff,
        standing_biomass_model_output,
        n_calibration_biomass_plots,
        mean_carex_cover_pct,
        biomass_origin_anova_table,
        biomass_origin_output,
        diversity_origin_anova_table
      )
      count_manuscript_stats(manuscript_files = manuscript_stat_files)
    }
  ),

  # manuscript
  # bibliography/csl are not always auto-discovered by tar_quarto file scanning
  tar_quarto(
    name = ms,
    path = "manuscript/main_manuscript.qmd",
    extra_files = c(
      "manuscript/bibliography.bib",
      "manuscript/ecology-letters.csl"
    )
  ),

  # SI
  tar_quarto(
    name = si,
    path = "manuscript/SI.qmd",
    extra_files = c(
      "manuscript/bibliography.bib",
      "manuscript/ecology-letters.csl"
    )
  )

  # tar_target(
  #   name = render_manuscript_pdf,
  #   command = {
  #     quarto::quarto_render(
  #       input = "manuscript/main_manuscript.qmd",
  #       output_format = "pdf"
  #     )
  #   }
  # ),

  # tar_target(
  #   name = render_manuscript_docx,
  #   command = {
  #     quarto::quarto_render(
  #       input = "manuscript/main_manuscript.qmd",
  #       output_format = "docx"
  #     )
  #   }
  # )

)