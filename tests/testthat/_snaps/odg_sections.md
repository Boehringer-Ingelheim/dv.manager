# build_hardcoded_hash_section lists a content hash per dataset

    Code
      cat(build_hardcoded_hash_section(hash_dataset_list(dataset_list)))
    Output
      ## Hardcoded Data hash:
      
       **name**: `a` **hash**: 4c5be99243505147
      
       **name**: `b` **hash**: e3d711106256114f
      
      These hashes are calculated in-app, they correspond to the data loaded in the app that created this output documentation.

# build_hardcoded_hash_section handles an empty dataset list

    Code
      cat(build_hardcoded_hash_section(hash_dataset_list(list())))
    Output
      ## Hardcoded Data hash:
      
      These hashes are calculated in-app, they correspond to the data loaded in the app that created this output documentation.

# build_dynamic_hash_section emits an asis loop checking the dataset-list variable against the in-app hashes

    Code
      cat(build_dynamic_hash_section_for(in_app_list))
    Output
      ## Dynamic Data hash:
      
      ```{r odg-dynamic_data_hash, echo = FALSE, results='asis'}
      local({
        in_app_hash <- structure(c("4c5be99243505147", "e3d711106256114f"), names = c("a", "b"))
        not_found <- "Dataset not found"
        for (name in union(names(odg_dataset_list), names(in_app_hash))) {
          hash <- if (name %in% names(odg_dataset_list)) {
            digest::digest(odg_dataset_list[[name]], algo = "xxhash64")
          } else {
            not_found
          }
          expected_hash <- if (name %in% names(in_app_hash)) in_app_hash[[name]] else not_found
          line <- sprintf("\n\n **name**: `%s` **hash**: %s", name, hash)
          if (!identical(hash, expected_hash)) {
            line <- paste0(
              "\n\n```{=latex}\n\\begin{alertdanger}\n```",
              "\n\n **Hash mismatch**: the data used to generate this document is not the data loaded in the app.",
              line,
              sprintf(" **in-app hash**: %s", expected_hash),
              "\n\n```{=latex}\n\\end{alertdanger}\n```"
            )
          }
          cat(line)
        }
      })
      ```
      
      These hashes are calculated while generating the output documentation and checked against those in the
      **Hardcoded Data hash** section. Any mismatch is highlighted.

# build_dynamic_hash_section handles zero datasets

    Code
      cat(section)
    Output
      ## Dynamic Data hash:
      
      ```{r odg-dynamic_data_hash, echo = FALSE, results='asis'}
      local({
        in_app_hash <- character(0)
        not_found <- "Dataset not found"
        for (name in union(names(odg_dataset_list), names(in_app_hash))) {
          hash <- if (name %in% names(odg_dataset_list)) {
            digest::digest(odg_dataset_list[[name]], algo = "xxhash64")
          } else {
            not_found
          }
          expected_hash <- if (name %in% names(in_app_hash)) in_app_hash[[name]] else not_found
          line <- sprintf("\n\n **name**: `%s` **hash**: %s", name, hash)
          if (!identical(hash, expected_hash)) {
            line <- paste0(
              "\n\n```{=latex}\n\\begin{alertdanger}\n```",
              "\n\n **Hash mismatch**: the data used to generate this document is not the data loaded in the app.",
              line,
              sprintf(" **in-app hash**: %s", expected_hash),
              "\n\n```{=latex}\n\\end{alertdanger}\n```"
            )
          }
          cat(line)
        }
      })
      ```
      
      These hashes are calculated while generating the output documentation and checked against those in the
      **Hardcoded Data hash** section. Any mismatch is highlighted.

# the dynamic hash chunk highlights changed datasets and those only one side has

    Code
      cat(printed)
    Output
      
      
      ```{=latex}
      \begin{alertdanger}
      ```
      
       **Hash mismatch**: the data used to generate this document is not the data loaded in the app.
      
       **name**: `a` **hash**: 4c5be99243505147 **in-app hash**: d2f4e68889aec86a
      
      ```{=latex}
      \end{alertdanger}
      ```
      
       **name**: `b` **hash**: e3d711106256114f
      
      ```{=latex}
      \begin{alertdanger}
      ```
      
       **Hash mismatch**: the data used to generate this document is not the data loaded in the app.
      
       **name**: `d` **hash**: 6beddb0fa38b45cf **in-app hash**: Dataset not found
      
      ```{=latex}
      \end{alertdanger}
      ```
      
      ```{=latex}
      \begin{alertdanger}
      ```
      
       **Hash mismatch**: the data used to generate this document is not the data loaded in the app.
      
       **name**: `c` **hash**: Dataset not found **in-app hash**: 194a9469fc6f7b82
      
      ```{=latex}
      \end{alertdanger}
      ```

# build_date_section embeds the date range and a per-dataset modification-time loop

    Code
      cat(build_date_section())
    Output
      
      ## Data Modification Dates:
      
       **Date range**:
      
      `r dv.manager::format_date_range(attr(odg_dataset_list, "date_range"))`
      
      ```{r odg-data_modification_dates, echo = FALSE, results='asis'}
      local({
        for (idx in seq_along(odg_dataset_list)) {
          mtime <- attr(odg_dataset_list[[idx]], "meta")[["mtime"]]
          mtime <- if (is.null(mtime)) "Time not available" else format(mtime)
          cat(sprintf(
            "\n\n **name**: `%s` **modification time**: %s",
            names(odg_dataset_list)[[idx]],
            mtime
          ))
        }
      })
      ```
      
      These dates are calculated while generating the output documentation.

# build_filter_txt_section prints the filter description in a verbatim block, without backslashes

    Code
      cat(build_filter_txt_section())
    Output
      ## Filters:
      
      ```{r odg-filter_txt, echo = FALSE, results='asis'}
      odg_filter_txt_tree <- dv.manager::txt_tree_from_filter_info(
        odg_dataset_list,
        odg_filter_info[["result"]][["filter_info"]],
        odg_filter_json
      )
      local({
        txt <- odg_filter_txt_tree[["txt"]]
        if (grepl("\\", txt, fixed = TRUE)) {
          cat("Note: backslashes (`\\`) in the filter description are printed as slashes (`/`).\n\n")
        }
        cat("\\begin{verbatim}", gsub("\\", "/", txt, fixed = TRUE), "\\end{verbatim}", sep = "\n")
      })
      ```
      
      An explicit call to the filter and parameters used can be found in the code that accompanies this output
      documentation. Range bounds marked (rounded) are printed with 15 significant digits, the filter applies their
      exact value. Check the code in the Rmd to see the exact value applied.

# build_filter_reference_section wraps the filter reference code so pandoc does not read it as markdown

    Code
      cat(build_filter_reference_section())
    Output
      
      # Filter references:
      
      ```{=latex}
      
      ```{r odg-filter_reference_list, echo = FALSE, results='asis'}
      local({
        references <- odg_filter_txt_tree[["references"]]
        if (length(references) == 0) {
          cat("No references found")
        } else {
          entries <- character(length(references))
          for (idx in seq_along(references)) {
            values <- paste0(
              "\\texttt{\"",
              dv.manager::odg_escape_latex(as.character(references[[idx]])),
              "\"}",
              collapse = " "
            )
            entries[[idx]] <- sprintf("\\textbf{Reference (%d):}\\\\\n%s", idx, values)
          }
          cat(sprintf("\\begin{flushleft}\n%s\n\\end{flushleft}", paste(entries, collapse = "\n\n")))
        }
      })
      ```
      
      ```

