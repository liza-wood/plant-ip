df_ex$examiner_name <- paste(str_extract(df_ex$examiner_first_name,
                                         '^\\w'),
                             df_ex$examiner_last_name) 