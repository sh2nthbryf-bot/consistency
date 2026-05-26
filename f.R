
# to make sure includegraphics works with here::here,stop it from turning absolute path into relative path
options(knitr.graphics.rel_path=F)

# 从github安装新版的officer来解决表内文字缩进的问题，平时可以注释掉
if (!require("pacman")) install.packages("pacman"); library(pacman)
# if (!require("imager")) install.packages("imager")

# p_load(equatiomatic, DiagrammeR)

p_load(tidyverse, flextable, officer, officedown, modelsummary, knitr, pinyin)
p_load(rmarkdown, glue)

#####
p_load(RColorBrewer, see, glue, here, questionr)

#####
p_load(showtext)
showtext_auto()

# 华文宋体
# 华文仿宋体
# 华文细黑
# font_add("STXIHEI", "STXIHEI.TTF")
# font_add("STSONG", "STSONG.TTF")
# font_add("STFANGSO", "STFANGSO.TTF")
# font_hei <- "STXIHEI"
# font_song <- "STSONG"
# font_fangsong <- "STFANGSO"

font_add("times", "times.ttf")
font_add("times", "times.ttf")
font_add("times", "times.ttf")
font_hei <- "times"
font_song <- "times"
font_fangsong <- "times"


# p_margins <- list(bottom=2.06,
#                   top= 2.26,
#                   right= 1.95,
#                   left= 1.75,
#                   header= 1.77,
#                   footer= 0.69,
#                   gutter= 0)

source(here("function/f_issue_param.R"))



get_VR <- function(dt_all){
  
  dt_group <- dt_all %>% 
    group_by(across(all_of(c("whoareyou", "source")))) %>%
    summarise(VR = 1- max(prob)) 
  
  return(dt_group)
  
}

# calculate accuracy for a given dt with colnames: whoareyou choose prob source
# dt_target: whoareyou choose p
get_accuracy_for_one <- function(dt_all, dt_target){
  dt_all <- dt_all %>% select(whoareyou, choose, prob, source)
  dt_all_with_anes <- dt_all %>% left_join(dt_target)
  dt_all_with_anes$pq <- dt_all_with_anes$p * dt_all_with_anes$prob
  
  dt_all_with_anes <- dt_all_with_anes %>% select(whoareyou, choose, pq, source)
  out <- dt_all_with_anes %>% 
    group_by(across(all_of(c("whoareyou", "source")))) %>%
    summarise(accuracy = sum(pq, na.rm = T)) 
  
  return(out)
}


get_answer_with_mode <- function(dt){
  dt_1 <- dt %>% subset(source == "ANES")
  dt_1$accuracy <- 1- dt_1$VR
  dt_1$source <- "Answer with Mode"
  dt_1$VR <- 0
  return(dt_1)
}


get_vr_accuracy <- function(keyword, n){
  
  dt_all <- read_rds(glue("{middle_dir}dt_{keyword}.rds")) %>% 
    subset(layer == n)
  
  dt_target <- dt_all %>% subset(source == "ANES")
  dt_target$p <- dt_target$prob
  dt_target <- dt_target%>% select(all_of(c("whoareyou", "choose", "p")))
  
  
  d1 <- get_VR(dt_all)
  d2 <- get_accuracy_for_one(dt_all, dt_target)
  dt <- full_join(d1, d2)
  
  out <- get_answer_with_mode(dt) %>% rbind(dt)
  
  return(out)
}

change_keyword <- function(keyword){
  out <- keyword %>% 
    str_replace("abortion", "Abortion") %>%
    str_replace("immig", "Immigration") %>%
    str_replace("gay_marriage", "Gay marriage") %>%
    str_replace("less_defense", "Less defense") %>%
    str_replace("medical_insurance", "Medical insurance") %>%
    str_replace("help_blacks", "Help blacks") %>%
    str_replace("protect_environment", "Protect environment")
  return(out)
}



## make function to get all from 
get_prob_data <- function(keyword, start_of_question, f_gpt, f_llama, dt_original, wt){
  
  # turn anes into structure similar to gpt and llama, which is weighted mean of personas
  
  col_pool <- c(keyword, glue("p_{4:0}_var"), "wgt_pre")
  
  f_anes <- subset(dt_original, select = col_pool)
  
  f_anes_layer_4 <- wtd.table(f_anes$p_4_var, f_anes[,1], weights = f_anes$wgt_pre) %>% prop.table(margin = 1) %>% as.data.frame()
  
  f_anes_layer_3 <- wtd.table(f_anes$p_3_var, f_anes[,1], weights = f_anes$wgt_pre) %>% prop.table(margin = 1) %>% as.data.frame()
  
  f_anes_layer_2 <- wtd.table(f_anes$p_2_var, f_anes[,1], weights = f_anes$wgt_pre) %>% prop.table(margin = 1) %>% as.data.frame()
  
  f_anes_layer_1 <- wtd.table(f_anes$p_1_var, f_anes[,1], weights = f_anes$wgt_pre) %>% prop.table(margin = 1) %>% as.data.frame() 
  
  f_anes_layer_0 <- wtd.table(f_anes$p_0_var, f_anes[,1], weights = f_anes$wgt_pre) %>% prop.table(margin = 1) %>% as.data.frame() 
  
  dt_anes <- rbind(f_anes_layer_4,
                   f_anes_layer_3,
                   f_anes_layer_2,
                   f_anes_layer_1,
                   f_anes_layer_0)
  
  colnames(dt_anes) <- c("whoareyou", "choose", "prob")
  
  dt_anes$choose <- dt_anes$choose %>% as.character() %>% as.numeric()
  dt_anes$source <- "ANES"
  # turn gpt into right data structure, na into 0
  opt_pool <- dt_anes$choose %>% unique()
  
  dt_gpt <- f_gpt %>% get_llm_gpt(opt_pool)
  dt_gpt$source <- "GPT4"
  # turn llama into right data structure, na into 0
  
  
  dt_llama <- f_llama %>% select(whoareyou = prompt, choose = answer, prob = norm_prob, source = modelname)
  
  dt_llama$whoareyou <- dt_llama$whoareyou %>% str_remove(start_of_question)
  
  dt_llama$source <- ifelse(dt_llama$source %>% str_detect("405B"), "Llama405B",
                            ifelse(dt_llama$source %>% str_detect("70B"), "Llama70B",
                                   ifelse(dt_llama$source %>% str_detect("8B"), "Llama8B", dt_llama$source)))
  dt_llama$prob <- ifelse(dt_llama$prob %>% is.na(), 0, dt_llama$prob)  
  
  out <- rbind(dt_anes, dt_gpt, dt_llama)
  
  out  <- add_covariates(out)
  
  out$layer <- 4 - rowSums(is.na(out[,c("sex", "race", "education", "religion")]))
  
  out <- out %>% left_join(wt)
  
  return(out)
}

# turn wide llm to long
get_long <- function(dt_temp, source, question){
  colnames(dt_temp) <- c("whoareyou", "choose", "prob")
  dt_temp$source <- source
  dt_temp$question <- question
  return(dt_temp)
}



# extract covariates from prompt
get_covariates <- function(v){
  sex <- v %>% str_extract("survey.You are .*?\\.") %>% 
    str_remove("survey.You are ") %>%
    str_remove("\\.$") #%>% str_to_title()
  race <- v %>% str_extract("male.You are .*?\\.") %>% 
    str_remove("male.You are ") %>%
    str_remove("\\.$") 
  education <- v %>% str_extract("education is .*?\\.") %>% 
    str_remove("education is ") %>%
    str_remove("\\.$") #%>% str_replace("achelor’s", "achelor's")
  religion <- v %>% str_extract("identity is .*?\\.") %>% 
    str_remove("identity is ") %>%
    str_remove("\\.$") 
  out <- data.frame(sex, race, education, religion)
  return(out)
}

# add covariates to whoareyou dt
add_covariates <- function(dt){
  cov <- get_covariates(dt$whoareyou)
  out <- cbind(dt, cov)
  return(out)
}

#########
# extract probs from gpt results 
get_prob <- function(response, opt){
  out <- response %>% str_extract(glue("{opt}, logprobs:.*?\\|")) %>% str_remove(".*logprobs:") %>% str_remove("\\|") %>% as.numeric() %>% exp()
  return(out)
}

# iterate through all existing choices and turn gpt file into right data structure, na into 0
get_llm_gpt <- function(f_gpt, opt_pool){
  
  out <- f_gpt$whoareyou %>% as.data.frame()
  
  for (x in opt_pool) {
    out <- out %>% cbind(f_gpt$response %>% get_prob(x))
  }
  colnames(out) <- c("whoareyou",(glue("choose_{opt_pool}")))
  
  f_gpt_long <- out %>% pivot_longer(cols = starts_with("choose"),
                                     names_to = "choose",
                                     names_prefix = "choose_",
                                     values_to = "prob")
  f_gpt_long$prob <- f_gpt_long$prob %>% replace_na(0)
  return(f_gpt_long)
  
}


get_levels <- function(vec, ref_v){
  vs <- unique(vec) %>% sort()
  vs <- vs[!is.na(vs)]
  vs <- vs[vs != ref_v]
  out <- c(ref_v, vs)
  return(out)
}

get_factor <- function(vec, ref_v){
  out <- factor(vec, levels = get_levels(vec, ref_v))
  return(out)
}


###########
saveimg <- function(img, name, width=6, height=6/10*6.18){
  img <- img #+ theme_bw()
  print(img)
  n <- str_c(name, ".png")
  ggsave(n, width = width, height = height, dpi = "retina")
}

get_dimension <- function(img, pagewidth=6) {
  fig <- imager::load.image(img)
  x <- pagewidth/imager::width(fig)
  w <-  pagewidth
  h <- imager::height(fig) * x
  return(c(w, h))
}

get_id <- function(key_tab, term){
  out <- which(key_tab==term)
  return(out)
}

to_ylab <- function(chr){
  out <- chr %>% str_split("") %>% unlist() %>% str_c(collapse = "\n")
  return(out)
}

# 给表格的标题设置字体，因为表格是flextable不适用模板里的style。跟图片标题（适用模板style）保持一致，采用黑体10号字。如果后者修改这里也要修改。

get_cap_font <- function(cap){
  property <- fp_text(font.family=font_hei, font.size = 10)
  out <- as_paragraph(as_chunk(cap, props = property))
  return(out)
}

# 从一个dataframe得到一个flextable，根据word文档录入图注和脚注

# 表格有几位小数？默认为2
# 设置表的字体, name= bookmark for crossreference, digit=2

# input 是一个flextable
# 有rownames要进入表格，可以让进入get_flex函数的表增加 %>% rownames_to_column(" ")

get_flex <- function(flex, name, cap, foot, digits=2){
  n <- length(flex$col_keys)
  tab <- flex %>%
    # flextable() %>%
    
    # set_formatter_type(fmt_double = "%.02f") %>%
    colformat_double(big.mark = ",", digits = digits) %>%
    fontsize(size = 10, part = "all") %>%
    font(fontname = font_song, part = "all") %>%
    align(align = "left", part = "all") %>%
    padding(padding.top = 0) %>%
    fit_to_width(max_width = 7) %>%
    set_caption(cap %>% get_cap_font(), 
                autonum = run_autonum(pre_label = "Table", post_label = ": ", 
                                      bkm=name %>% str_remove_all("[^alpha]"), prop = fp_text(font.family=font_hei, font.size = 10, bold = F))) %>%
    ftExtra::colformat_md(part = "all")
  
  if(foot %>% is.na()==F){
    
    tab <- tab %>% 
      add_footer_row(values = ftExtra::as_paragraph_md(foot), 
                     colwidths = n) %>%
      italic(italic = TRUE, part = "footer") %>%
      fontsize(size = 10, part = "footer") %>%
      font(fontname = font_fangsong, part = "footer") 
    # 给表格加注释
  }
  
  
  
  return(tab)
}

reset_name <- function(cha, old, new){
  out <- ifelse(cha %>% str_detect(old), new, cha)
  return(out)
}



# 用来获得最后的作者信息的函数。如果作者姓名为两个字，在其间加入两个空格使之与三个字的一样宽
get_author <- function(author){
  author_text <- character()
  for (i in 1:length(author)) {
    temp_a <- ifelse(nchar(author[i]) == 2, str_c(str_sub(author[i], 1,1),"   ",str_sub(author[i], 2,2)), author[i])
    author_text <- c(author_text, temp_a)
  }
  author_text <- str_c(author_text, collapse = "  ")
  return(author_text)
  
}

# 小四开页边距算完了之后以12为宜；A4以17为宜

# 在临时文件里看表的大小用来调宽度

get_word <- function(tb, tf="temp.docx"){
  sect_properties <- prop_section(
    page_size = page_size(
      orient = "portrait",
      width = 8.3, height = 11.7
    ),
    type = "continuous",
    page_margins = page_mar(
      bottom=2.06,
      top=2.26,
      right= 1.95,
      left=1.75,
      header= 1.77,
      footer= 0.69,
      gutter=0))
  tb %>% save_as_docx(path = tf, pr_section = sect_properties, align = "center")
}



# 从文后注转为脚注，把引用文献挪到标点后面

move_citation <- function(to_move, punc=c("。", "，", "？", "；")){
  to_extract <- str_c("(?<!”)\\[@[^\\[]*?\\]", punc)
  
  for (i in 1:length(to_extract)) {
    to_e <- to_extract[i]
    to_be_replaced <- to_move %>% str_extract_all(to_e, simplify = F)
    
    to_be_replaced <- to_be_replaced %>% unlist() %>% unique()
    to_be_replaced <- to_be_replaced %>% str_replace_all("\\[", "\\\\[")
    to_be_replaced <- to_be_replaced %>% str_replace_all("\\]", "\\\\]")
    
    if(length(to_be_replaced) > 0){
      to_replace <- str_c(punc[i], to_be_replaced %>% str_remove_all(punc[i]))
      for (j in 1:length(to_replace)) {
        to_move <- to_move %>% str_replace_all(to_be_replaced[j], to_replace[j])
      }
    }
  }
  return(to_move)
}

# replace[insert table] and [insert figure] by child

replace_multiple <- function(to_ap,to_be_replaced, to_replace){
  pos <- which(to_ap %>% str_detect(to_be_replaced))
  if(length(pos > 0)){
    
    for (i in 1:length(pos)) {
      to_ap <- append(to_ap, to_replace, pos[i]+i*length(to_replace)-length(to_replace))
    }
    pos2 <- which(to_ap %>% str_detect(to_be_replaced))
    to_ap <- to_ap[-pos2]
  }
  return(to_ap)
}

replace_insert <- function(text){
  text <- text %>% 
    replace_multiple(to_be_replaced = "\\[[^@]*table.*\\]",
                     to_replace = c("```{r child=here::here('function/insert_table.Rmd')}","```")) %>% 
    replace_multiple(to_be_replaced = "\\[[^@]*figure.*\\]",
                     to_replace = c("```{r child=here::here('function/insert_figure.Rmd')}","```"))
  return(text)
}

# https://community.rstudio.com/t/replacing-multiple-patterns-via-str-replace/111642/2
# 给一个一对一的词典（两个vector）一一进行string replace all
replace_all_multiple <- function(words, pattern,to_replace){
  str <- list()
  str$pattern <- pattern
  str$replacement <- to_replace
  out <- reduce2(str$pattern, str$replacement, str_replace_all, .init = words)
  return(out)
}


translate_name <- function(text, translator=readxl::read_xlsx("bib/name_translate.xlsx")[,1:2]){
  colnames(translator) <- c("key", "name_cn")
  translator$key <- translator$key %>% str_squish() %>% str_to_lower()%>%str_remove_all("[^[a-z]]")
  translator$name_cn <- translator$name_cn %>% str_squish()
  
  text <- text %>% str_replace_all("` ", "`") %>% str_replace_all(" `", "`")
  
  to_be_trans <- text %>% str_extract_all("`[^@^`]+?`", simplify = T)
  to_be_trans <- to_be_trans %>% as.character()
  to_be_trans <- to_be_trans[to_be_trans !=""]
  to_be_trans <- to_be_trans[to_be_trans %>% str_detect("`r .*`") == F]
  to_be_trans <- to_be_trans %>% unique()
  
  list_to_be_trans <- data.frame(to_be_trans, key=to_be_trans %>% str_remove_all("`") %>% str_to_lower() %>% str_remove_all("[^[a-z]]"))
  
  list_to_be_trans <- merge(list_to_be_trans, translator, all.x = T)
  
  text <- text %>% replace_all_multiple(list_to_be_trans$to_be_trans, list_to_be_trans$name_cn)
  return(text)
  
}

replace_bmk <- function(text){
  out <- text %>% replace_all_multiple(str_c("Table",1:9),
                                       str_c("Table \\\\@ref(tab:", 1:9, ") "))
  return(out)
}

################################

# https://github.com/rstudio/rmarkdown-cookbook/issues/324
# replace stuff in a bib file
replace_str_in_item <- function(input, old, new, item){
  input[input %>% str_detect(item)] <- input[input %>% str_detect(item)] %>% str_replace_all(old, new)
  return(input)
}



########################

# PromptLabelBest is to set the prompt for the best label

PromptLabelBest <- function(meta_data, topic_data, batch_size, bestfive = FALSE, context = FALSE) {
  
  # this function takes three variable in 
  # meta_data should be a one line dataframe. The papar_topic and corpus_des 
  # provides information for further labeling.
  
  num_batches <- ceiling(nrow(topic_data) / batch_size)
  chat_prompts <- c()
  
  # deciding whether provides context, the context is stored in the meta data. 
  if (context) {
    initial_prompt <- paste0("Could you please help me with labeling the following topics based on their top terms? We are analyzing ",meta_data$paper_topic)
    initial_prompt <- paste(initial_prompt, "and have trained a topic model on a corpus of", sep = " ")
    initial_prompt <- paste(initial_prompt, meta_data$corpus_des, sep = " ")
    initial_prompt <- paste0(initial_prompt, ".")
    initial_prompt <- paste0(initial_prompt, "The top terms for a few topics are listed below:", sep = " ")
  } else {
    initial_prompt <- "Could you please help me with labeling the following topics from a topic model based on their top terms? The top terms fo a few topics are listed below:"
  }
  
  for (n in 1:num_batches) {
    start_row <- (n - 1) * batch_size + 1
    end_row <- min(n * batch_size, nrow(topic_data))
    chat_prompt <- initial_prompt
    
    # Setting the topics
    for (i in start_row:end_row) {
      chat_prompt <- paste(chat_prompt, "Topic ", sep = "\n")
      chat_prompt <- paste0(chat_prompt, as.character(i))
      chat_prompt <- paste0(chat_prompt, ": ")
      chat_prompt <- paste0(chat_prompt, topic_data$key_terms[i])
    }
    
    # here check whether provide best five or the best one
    if (bestfive) {
      # Setting the answer format
      chat_prompt <-
        paste(
          chat_prompt,
          "Your answer should only consist of 5 candidates for the best label for each topic. Output in the following format: 'Topic N: {label1}; {label2}; {label3}; {label4}; {label5}'.Start a new line for each topic. Do not output anything else.",
          sep = "\n"
        )
    } else {
      # Setting the answer format
      chat_prompt <-
        paste(
          chat_prompt,
          "Your answer should only consist of the best label for each topic in the following format: 'Topic N: {label}' on a separate line for each topic.",
          sep = "\n"
        )
    }
    
    # Prompts for each round are stored in this vector
    chat_prompts <- append(chat_prompts, chat_prompt)
  }
  
  # return the a dataframe 
  return(chat_prompts)
}


####### 这些是用来处理bib的函数
# https://stackoverflow.com/questions/43641874/subset-by-multiple-ranges
get_all_bib<- function(bib_text){
  temp1 <- bib_text[bib_text %>% str_detect("^@Comment" )== F]
  
  keylines <- which(temp1 %>% str_detect("^@"))
  endlines <- which(temp1 %>% str_detect("^\\}"))
  
  
  #  category <- temp1 %>% str_extract("@.*?\\{") %>% str_remove("@") %>% str_remove("\\{")
  #  key <- temp1 %>% str_extract("@.+?\\{.*?,") %>% str_remove(",") %>% str_remove("@.*?\\{") 
  
  
  othercol <- temp1 %>% str_extract_all(".*?=") %>% unlist() %>% str_squish() %>% str_remove(" =") %>% unique()
  
  to_check <- c("@.*?\\{", "@.+?\\{.*?,", glue::glue("{othercol} *="))
  
  colnames_all <- c("category", "key", othercol)
  
  
  serial <- list()
  for (i in 1:length(to_check)) {
    temp2 <-  which(temp1 %>% str_detect(to_check[i])) %>% lapply(data.table::between, lower=keylines, upper=endlines)
    
    whichitem <- temp2 %>% lapply(which) %>% unlist()
    
    whatvalue <- temp1 %>% str_extract(glue::glue("{to_check[i]}.*"))
    whatvalue <- whatvalue[whatvalue %>% is.na() == F]
    
    serial[[i]] <- list(to_check[i], whichitem, whatvalue)
  }
  
  
  container <- rep(NA,length(keylines))
  
  vars <- list()
  for (i in 1:length(to_check)) {
    temp3 <- container
    temp3[serial[[i]][2]  %>% unlist() ] <- serial[[i]][3] %>% unlist()
    vars[[i]] <- list(serial[[i]][1] %>% unlist(), temp3)
  }
  
  dt <- matrix(nrow = length(keylines), ncol = 0)
  for (i in 1:length(vars)) {
    dt <- dt %>% cbind(vars[[i]][2] %>% unlist())
  }
  dt <- dt %>% as.data.frame()
  colnames(dt) <- colnames_all
  
  dt$category <- dt$category %>% str_extract("@.*?\\{") %>% str_remove("@") %>% str_remove("\\{")
  dt$key <- dt$key %>% str_remove(",") %>% str_remove("@.*?\\{") 
  
  for (i in 3:ncol(dt)) {
    dt[,i] <- dt[,i] %>% str_squish() %>% 
      str_remove(".*= ") %>% str_remove("^\\{") %>% str_remove(",$")%>% str_remove("\\}$")
  }
  
  return(dt)
}


# 把一个bib变成一行dataframe。input 一个表示bib的character。output 一个从character来的dataframe
# get_one_bib <- function(temp1){
#   category <- temp1[1] %>% str_extract("@.*?\\{") %>% str_remove("@") %>% str_remove("\\{")
#   key <- temp1[1] %>% str_extract("\\{.*?,") %>% str_remove(",") %>% str_remove("\\{")
#   temp2 <- temp1[2:(length(temp1)-1)] 
#   othercol <- temp2 %>% str_extract_all(".*?=") %>% unlist() %>% str_squish() %>% str_remove(" =")
#   othervalue <-  temp2 %>% str_extract_all("=.*?$") %>% unlist() %>% str_squish() %>% 
#     str_remove("= ") %>% str_remove("^\\{") %>% str_remove(",$")%>% str_remove("\\}$")
#   df1 <- c(category, key,othervalue) %>% t() %>% as.data.frame()
#   colnames(df1) <- c("category", "key", othercol)
#   return(df1)
# }

# 把多个bib变成一个dataframe。input：包含多行的character，output： dataframe
# get_all_bib <- function(bib_text){
#   keylines <- which(bib_text %>% str_detect("^@") & bib_text %>% str_detect("^@Comment") == F )
#   endlines <- which(bib_text %>% str_detect("^\\}"))
#   print(glue::glue("n of keyline is the same as n of endline? {length(keylines) == length(endlines)} \n "))
#   out <-data.frame(key = character())
#   for (i in 1:length(keylines)) {
#     temp1 <- bib_text[keylines[i]:endlines[i]]
#     temp2 <- get_one_bib(temp1)
#     out <- suppressMessages(out %>% dplyr::full_join(temp2))
#   }
#   return(out)
# }

# 把多个bib变成一个dataframe。input：包含多行的character，output： dataframe
# get_all_bib2 <- function(bib_text){
#   keylines <- which(bib_text %>% str_detect("^@") & bib_text %>% str_detect("^@Comment") == F )
#   endlines <- which(bib_text %>% str_detect("^\\}"))
#   print(glue::glue("n of keyline is the same as n of endline? {length(keylines) == length(endlines)} \n "))
#   temp2 <- list()
#   for (i in 1:length(keylines)) {
#     temp1 <- bib_text[keylines[i]:endlines[i]]
#     temp2[[i]] <- get_one_bib(temp1)
#   }
#   out <- suppressMessages(temp2 %>% reduce(full_join))
#   
#   
#     return(out)
# }



# 读取bib文件，对其进行变成dataframe的操作。input：文件地址。output：dataframe
bib_to_df <- function(b, encoding="UTF-8"){
  bib_text <- readLines(b, encoding = encoding)
  out <- get_all_bib(bib_text = bib_text)
  return(out)
}

# 把一个bib的dataframe中的一行变成一段character向量。
send_one_bib <- function(item){
  keyline <- str_c("@", item$category, "{", item$key, ",")
  endline <- c("}", "")
  values <-  str_c("{", item, "}")
  content <- glue::glue("  {colnames(item)} = {values},")[-c(1,2)]
  content <- content[content %>% str_detect("NA,$") == F]
  content <-  ifelse(content %>% str_detect("  month = "), content %>% str_remove("\\{") %>% str_remove("\\}"), content)
  out <- c(keyline, content, endline)
  return(out)
}

# 把一个bib的dataframe的所有行变成一片character向量，也就是一个bib文件的内容
send_all_bib <- function(df){
  out <- character()
  for (i in 1:nrow(df)) {
    item <- df[i,]
    temp <- send_one_bib(item)
    out <- c(out, temp)
  }
  return(out)
}

# 把bib文件的内容写入path，input: 一个bib的dataframe
df_to_bib <- function(df, path){
  out <- df %>% send_all_bib()
  writeLines(out, path, useBytes = T)
}

# title booktitle
# 2. 把标题中的<>替换成单书名号〈〉
replace_bad_title_bracket <- function(s){
  out <- s %>% str_replace_all("<", "〈") %>% str_replace_all(">", "〉")
  return(out)
}

# 替换题目中冒号不空格的情况
replace_bad_title_colon <- function(s){
  allletters <- c(LETTERS, letters)
  colonletters <- str_c(":", allletters) 
  colonspaceletters <- str_c(": ", allletters) 
  for (i in 1:length(colonletters)) {
    s <- s %>% str_replace_all(colonletters[i],colonspaceletters[i])
  }
  return(s)
}

# author translator
# 1. 姓名连接符中的长横dash“—”换成短横hyphen“-”
replace_bad_author_dash <- function(s){
  out <- s %>% str_replace_all("—", "-") %>% str_replace_all(">", "〉")
  return(out)
}

# 替换外国人名中间名不加.的情况
replace_bad_author_middle_name <- function(s){
  LETTERSeol<- str_c(LETTERS, "$")
  LETTERSspace <- str_c(LETTERS, " ")
  LETTERSdot <- str_c(LETTERS, "\\. ")
  LETTERSdotcnol <- str_c("·", LETTERS, "\\.")
  LETTERSdotcnnew <- str_c("·", LETTERS, "·")
  
  for (i in 1:length(LETTERS)) {
    s <- s %>% str_replace_all(LETTERSspace[i], LETTERSdot[i]) %>%
      str_replace_all(LETTERSeol[i], LETTERSdot[i]) %>%
      str_replace_all(LETTERSdotcnol[i], LETTERSdotcnnew[i])
  }
  
  out <- s %>% str_replace_all("Jr ", "Jr. ") %>% str_replace_all("Jr$", "Jr.$") %>% str_replace_all("Jr,", "Jr.,") %>%
    str_replace_all("Sr ", "Sr. ") %>% str_replace_all("Sr$", "Sr.$") %>% str_replace_all("Sr,", "Sr.,")
  return(out)
}

# key
# 替换key中的非法字符
replace_bad_key <- function(s){
  out <- s %>% str_remove_all("·") %>% str_remove_all("’") %>% str_remove_all("—")
  return(out)
}

# note
# 对于中文文献（题目中包含中文字符），生成作者拼音的note
# "[\u4e00-\u9fa5]" = 所有中文字符
get_note_cn <- function(df){
  df$note <- ifelse(df$title %>% str_detect("[\u4e00-\u9fa5]"),
                    df$author %>% str_remove_all(" and ") %>% get_pinyin_replace() %>% str_remove_all("[^[:alpha:]]"),
                    df$note)
  return(df)
}

# 对原始文献进行处理，步骤包括上面这些函数
process_bib_df <- function(df){
  pool <- colnames(df)
  if("key" %in% pool){df$key <- df$key %>% replace_bad_key()}
  if("author" %in% pool){df$author <- df$author %>% replace_bad_author_middle_name() %>% replace_bad_author_dash()}
  if("translator" %in% pool){df$translator <- df$translator %>% replace_bad_author_middle_name() %>% replace_bad_author_dash()}
  if("title" %in% pool){df$title <- df$title %>% replace_bad_title_bracket() %>% replace_bad_title_colon()}
  if("booktitle" %in% pool){df$booktitle <- df$booktitle %>% replace_bad_title_bracket() %>% replace_bad_title_colon()}
  out <- df %>% get_note_cn()
  return(out)  
}

# 从一个rmd文件里提取所有用到的key

extract_bibkey <- function(rmd){
  temp <- readLines(rmd)
  temp2 <- temp %>% str_extract_all("@.*?[ .;\\]]") %>% unlist() %>% unique()
  temp3 <- temp2 %>% str_remove_all("\\]") %>% 
    str_remove_all(" ") %>% 
    str_remove_all(";") %>% 
    str_remove_all(",") %>% 
    str_remove_all("\\.") %>% 
    str_remove_all("@") 
  return(temp3)
}


##### 下面是对汉字进行拼音化的函数
# get Lidai 李代 from 李代
get_pinyin_add <- function(s){
  temp1 <- s %>% py(sep="", dic=pydic(method = "toneless", dic = "pinyin2")) %>% str_to_title()
  out <- str_c(temp1, s, sep = " ")
  return(out)
}

# get Lidai from 李代
get_pinyin_replace <- function(s){
  temp1 <- s %>% py(sep="", dic=pydic(method = "toneless", dic = "pinyin2")) %>% str_to_title()
  return(temp1)
}

# 对一个col，如果有note说明是中文的，获得 Lidai 李代 from 李代
cn_add <- function(s){
  out <- ifelse(bib$note %>% is.na() == F & s %>% is.na() == F, 
                s %>% get_pinyin_add(),s)
  return(out)
}

# 对一个col，如果有note说明是中文的，获得 Lidai from 李代
cn_rep <- function(s){
  out <- ifelse(bib$note %>% is.na() == F & s %>% is.na() == F, 
                s %>% get_pinyin_replace(),s)
  return(out)
}

# 这是中英文同时出现在bib里有的情况，由于还涉及到内插，替换比较麻烦，改成只出现英文，见下一个函数。
# 中国人的姓名姓氏在前，默认一个字姓，获得 Li, Dai 李代 from 李代
# get_surname <- function(s){
#   surname <- str_sub(s, 1,1)
#   firstname <- str_sub(s, 2,nchar(s)) 
#   out <- ifelse(s %>% str_detect("[\u4e00-\u9fa5]"),
#                                   str_c(str_c(surname, ", ", firstname) %>% 
#                                     get_pinyin_replace(), " ", s),
#                                   s)
#   return(out)
# }

# 中国人的姓名姓氏在前，默认一个字姓，获得 Li, Dai 李代 from 李代
get_surname <- function(s){
  surname <- str_sub(s, 1,1)
  firstname <- str_sub(s, 2,nchar(s)) 
  out <- ifelse(s %>% str_detect("[\u4e00-\u9fa5]"),
                str_c(str_c(surname, ", ", firstname) %>% 
                        get_pinyin_replace()),
                s)
  return(out)
}

# 对于有多个作者的情况
get_all_surname <- function(t){
  temp <- t %>% str_split(" and ") %>% lapply(get_surname) %>% lapply(str_c, collapse = " and ")
  out <- unlist(temp)
  return(out)
}

