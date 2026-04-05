#导入初始数据框，记得改斜杠
rm(list=ls())
ads <- read.csv("C:\\Users\\lwy55\\Desktop\\2025UIBEAI项目-序号31.csv")
class(ads$annotated_label)
str(ads)
head(ads$annotated_label)

#只看文本信息和纠正后的标签
main_information <- ads[,c("segment_text","annotated_label")]
class(main_information)
head(main_information)
str(main_information)

#看看招聘广告中哪类标签语句最多,再降序排序
label_count <- table(main_information$annotated_label)
label_count
label_count_sorted <- sort(label_count,decreasing = TRUE)
label_count_sorted
df_sorted <- data.frame(label_count_sorted)
df_sorted

barplot(df_sorted$Freq,
        col = rainbow(length((df_sorted$Freq))),
        names.arg = df_sorted$Var1,
        cex.names = 0.7,
        las=2,
        cex.legend =0.3,
        args.legend = list(x="topright"),
        main = "文本条目数分布",
        legend.text = df_sorted$Var1,
        ylab= "条目数",
        )

class(main_information$segment_text)
#定义用来切割文本的函数
counting <- function(text) {
  clean_text <- unlist(strsplit(text,split="[^[:alpha:] ]| +|\t|\n|\""))
  clean_text <- tolower(subset(clean_text,clean_text!=""))
  word_num <- length(clean_text)
  
  return(word_num)
}

#用sapply统计每条segment_text的单词数,返回向量，新增word_count列
main_information$word_count <- sapply(main_information$segment_text, counting)
head(main_information)
class(main_information)

#用tapply按标签汇总单词数
label_total_words <- tapply(
  X = main_information$word_count,  # 要汇总的列：每条文本的单词数
  INDEX = main_information$annotated_label,  # 分组依据/标签
  FUN = sum  #求总单词数）
)
class(label_total_words)  #返回array

#总单词数降序排序+转数据框
label_total_words_sorted <- sort(label_total_words, decreasing = TRUE)

df_total_words <- data.frame(
  all_labels = names(label_total_words_sorted),  #names()返回character vector
  words_sum = as.numeric(label_total_words_sorted)  # 转数值型，避免因子
)
df_total_words

# 画总单词数条形图
barplot(df_total_words$words_sum,
        col = rainbow(nrow(df_total_words)),
        names.arg = df_total_words$all_labels,
        main = "各标签总单词数分布",
        las = 2,  # 旋转x轴标签，避免重叠
        cex.names = 0.8)  # 缩小标签字体


###################看看responsibilities里的高频词#################

#先筛选行只保留responsibilities，得到data.frame
filtered_text <- subset(main_information, 
                        annotated_label == "Responsibilities")
#再索引列，看文本
responsibilities_text <- filtered_text$segment_text

class(responsibilities_text)
length(responsibilities_text) 
head(responsibilities_text)  

#合并文本
all_responsibilities <- paste(responsibilities_text, collapse = " ")

#改一下之前写的counting函数,数每一段有多少个单词
counting2 <- function(text) {
  clean_text <- unlist(strsplit(text,split="[^[:alpha:] ]| +|\t|\n|\""))
  clean_text <- tolower(subset(clean_text,clean_text!=""))
  
  return(clean_text)
}

responsibilities_text_counting <- sapply(all_responsibilities, counting2)
head(responsibilities_text_counting)
class(responsibilities_text_counting)

#数数
freq_r <- table(responsibilities_text_counting)
freq_r
df_r <- data.frame(freq_r)
df_r
index_r <- order(df_r$Freq,decreasing = TRUE)

df_r <- df_r[index_r,]   #按index给行排序，保留所有列
head(df_r,10)

#去掉停用词
stopWords<-c("a","an","the","is","are","be","to","on","in",
             "for","and","of","by","at","as","this","said",
             "is","that","would","not","it","from","could","but",
             "with","all","or","work","our","other","duties","will",
             "you","our","other","reponsibilities","responsible","up","be",
             "jobs","s")
df_r <- subset(df_r,!df_r$responsibilities_text_counting %in% stopWords)
head(df_r,20)


###################看看Qualifications里的高频词#################

#把之前的分析封装成函数
theme_word_analysis <- function(label_name) {
  texts <- main_information$segment_text[
    main_information$annotated_label == label_name
  ]
  
  if (length(texts) == 0) {
    cat("没有找到标签:", label_name, "\n")
    return(NULL)
  }
  
  all_text <- paste(texts, collapse = " ")
  words <- unlist(strsplit(tolower(all_text), "[^[:alpha:]]+"))
  words <- words[words != ""]
  
  freq_table <- sort(table(words), decreasing = TRUE)
  
  # 先创建数据框
  df <- data.frame(
    word = names(freq_table),
    frequency = as.numeric(freq_table),
    row.names = NULL
  )  # 这里结束 data.frame()
  
  # 然后定义停用词并过滤
  stopWords <- c("a","an","the","is","are","be","to","on","in",
                 "for","and","of","by","at","as","this","said",
                 "is","that","would","not","it","from","could","but",
                 "with","all","or","work","our","other","duties","will",
                 "you","our","other","reponsibilities","responsible","up","s")
  
  df <- subset(df, !df$word %in% stopWords)
  
  return(df)
}

qual_df <- theme_word_analysis("Qualifications")
head(qual_df, 20)


###################生成词云#################
# 安装词云包（仅第一次需要）
install.packages("wordcloud")
library(wordcloud)

# 画Responsibilities高频词云（取前50个）
top50_r <- head(df_r, 50)
wordcloud(
  words = top50_r$responsibilities_text_counting,
  freq = top50_r$Freq,
  min.freq = 1,
  max.words = 50,
  random.order = FALSE,  # 按频率排序，高频词居中
  colors = brewer.pal(8, "Dark2")
)

# 画Qualifications前20个高频词横向条形图
top20_q <- head(qual_df, 20)
barplot(
  height = top20_q$frequency,
  names.arg = top20_q$word,
  cex.names = 0.7,
  xlim = c(0,250*1.1),
  horiz = TRUE,  # 横向
  las = 1,       # 标签水平显示
  col = heat.colors(20),
  main = "Qualifications 高频词TOP20",
  xlab = "频次"
)

