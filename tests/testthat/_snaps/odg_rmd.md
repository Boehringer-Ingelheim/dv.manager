# odg_element_formatters writes a section header only for the first element of a module

    Code
      cat(header(make_element(is_first_module_element = TRUE)))
    Output
      \section{Module 1}
      
      \subsection{Element 1}
      

---

    Code
      cat(header(make_element(is_first_module_element = FALSE)))
    Output
      \subsection{Element 1}
      

# odg_element_formatters flags errors with alertwarning

    Code
      cat(out)
    Output
      \section{Module 1}
      
      \subsection{Element 1}
      
      
      
      ```{=latex}
      \alertwarning{boom}
      ```

# build_odg_rmd assembles the document from all pieces, in order

    Code
      cat(rmd)
    Output
      FIXTURE_HEADER_TEMPLATE
      
      ```{r odg-data_source}
      df <- load_data()
      filtered_df <- filter_data(df)
      ```
      
      \pagestyle{headings}
      
      CHUNK MARKUP
      
      \subsection{Element 2}
      
      
      
      ```{=latex}
      \alertwarning{boom}
      ```
      
      \pagestyle{plain}
      
      # Data source
      
      FIXTURE_DATE_SECTION
      
      FIXTURE_HARDCODED_HASH_SECTION
      
      FIXTURE_DYNAMIC_HASH_SECTION
      
      FIXTURE_FILTER_TXT_SECTION
      
      FIXTURE_FILTER_REFERENCE_SECTION
      
      FIXTURE_SESSION_INFO_TEMPLATE
      
      FIXTURE_FOOTER_TEMPLATE
      

