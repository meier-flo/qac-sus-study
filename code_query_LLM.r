require(ellmer)
require(jsonlite)


send_queries_to_openAI<-function(df_chunk){
  outfile <- "results_partial.csv"
  df_chunk%>%pull(2)->queries
  #Get a vector of around 10 headlines and turn it into the user prompt  
  query_prompt<-paste('<query>',queries,'</query>',sep = '')
  query_prompt<-paste(queries,collapse='\n')
  

  #system prompt
  instruct_json<-"You are an expert in reading, understanding and cateogrising product search queries and you love JSON.
                You will be provided with multiple queries (delimited with XML tags). 
                Create and return a JSON with one object per query.
                Each object has one key. The key of the object is: 
                category: the category of the product search query. 
                The category is one of the following:
                'Books',
                'Films, TV, Music and Games',
                'Electronics and Computers',
                'Home, Garden and DIY',
                'Toys, Children and Baby',
                'Clothes, Shoes and Watches',
                'Sports and Outdoors',
                'Food and Grocery',
                'Health and Beauty',
                'Car and Motorbike',
                'Business, Industry and Science',
                'Stationery & Office Supplies',
                'None of the above'.
                Just return the JSON and no other commentary."
  
  chat <- chat_openai(instruct_json,
                      model = "gpt-5-nano")
  
  invisible(capture.output(chat$chat(query_prompt)->raw_text_output))
  #turn the raw output into data.frame
  raw_text_output%>%str_remove("```json")%>%str_remove('```')%>%fromJSON()->result_df
  
  if (nrow(result_df) != nrow(df_chunk)) {
    warning(glue::glue("Mismatch: {nrow(result_df)} vs {nrow(df_chunk)}. Padding with NA."))
    result_df <- data.frame(category = rep(NA, nrow(df_chunk)))
  }
  
  result_df<-cbind(result_df,df_chunk)
  write_csv(result_df, outfile, append = file.exists(outfile))
  return(result_df)
  Sys.sleep(2)
}


# ------------
set.seed(12345)
final_logical%>%select(query_id,final_search_term)%>%
  sample_n(size=100)%>%write_csv("category_coding.csv")

#After the manual gold standard coding
category_coding_FM <- read_csv("category_coding_FM.csv")

#Create a list with batches 
split_vector <- split(category_coding_FM$final_search_term, ceiling(seq_along(category_coding_FM$final_search_term) / 10))

# Send to OPENAI and retrieve the results 
map(split_vector,send_queries_to_openAI)%>%list_rbind()->test

bind_cols(gold_coded_final,category_coding_FM)%>%
            select(queries,category,codes_florian)%>%
              mutate(agreement = ifelse(category==codes_florian,1,0))%>%view()
                  count(agreement)

# -------------------------------------
                  
final_logical%>%select(query_id,final_search_term,
                green_terms_final,consumption_terms_final)->final_logical_llm
                  
chunk_size <- 10  # adjust to fit token limits
chunks <- split(final_logical_llm, (seq_len(nrow(final_logical_llm)) - 1) %/% chunk_size)
                  
chunks_new <- chunks[3487:length(chunks)]
        
complete <- imap(chunks_new, function(df_chunk, idx) {
  message("Processing chunk ", idx, " of ", length(chunks_new))
  send_queries_to_openAI(df_chunk)
}) %>% list_rbind()


#### After the data was collected 
results_partial <- read_csv("results_partial.csv")

results_partial%>%filter(!is.na(category))%>%
                    filter(!is.na(query_id))%>%
                    distinct()%>%write_csv('queries_coded_final.csv')
                      
                    



missing_chunks <- split(missing_queries, (seq_len(nrow(missing_queries)) - 1) %/% chunk_size)

#chunks_new <- chunks[3487:length(chunks)]

complete <- imap(missing_chunks, function(df_chunk, idx) {
  message("Processing chunk ", idx, " of ", length(missing_chunks))
  send_queries_to_openAI(df_chunk)
}) %>% list_rbind()





                  
                  