#Step 3 library 호출 후 변수 선언
# install.packages("dplyr")
# install.packages("stringr")
# install.packages("httr")
# install.packages("rvest")

library(dplyr)
library(stringr)
library(httr)
library(rvest)


start <- proc.time() # 웹 스크래핑에 소요되는 시간 측정
good_reads<- data.frame() # 빈 데이터 프레임 생성
cnt<- 1 # 데이터 저장을 위해 row를 이동할 수 있도록 cnt 값 설정
tmp_title <- NULL
tmp_author <- NULL
tmp_rating <- NULL
tmp_ratingcount <- NULL
tmp_reviewcount <- NULL
tmp_summary<- NULL

#Step 4 검색 결과를 나타내는 url에서 a노드의 속성인 href가 /search?=page= 으로 시작하는 정보들에 대한  text를 받아들이면
# 2페이지 부터 next까지 중간에 gap을 제외하고 수집 가능. 이후 맨 마지막 항이 next, 그 전 항이 마지막 페이지의 숫자가 담긴 것이므로
# 전체 길이에서 1을 뺀 값으로 인덱싱을 해서 lastpage에 마지막 페이지의 숫자 부여.
url <- 'https://www.goodreads.com/search?q=harry+potter&qid=ARCHIVED'
pagenums <- read_html(url) %>% html_nodes('a[href^="/search?page="]') %>% html_text
lastpage<-as.numeric(pagenums[length(pagenums)-1])
#Step 5 for 문을 이용해 처음부터 마지막 페이지까지 접근, 오류가 생길 것을 위해 여기서 부터 tryCatch 사용
for (h in 1: lastpage){
  tryCatch({
    tmp_url0<-paste0('https://www.goodreads.com/search?page=',h,'&qid=ARCHIVED&query=harry+potter&tab=books&utf8=%E2%9C%93')
    #Step 6 서적 제목의 링크로 이동할 수 있는 URL 수집
    tmp_list <- read_html(tmp_url0) %>% html_nodes('table.tableList') %>%
      html_nodes('a[href^="/book"]') %>% html_attr('href')
    # tmp_list의 중복되는 데이터 제거
    tmp_list<- unique(tmp_list)

    #Step 7 for 문을 이용해 해당 페이지에 있는 모든 서적에 대해 링크로 이동하는 코드 작성, 이 때 %2B를 +로 변경
    for (i in 1: length(tmp_list)){
      #진행 여부를 표시
      cat("Processing ", i, "-th book of ", h, "-th page \n", sep="")
      tryCatch({
        tmp_url1<-paste0('https://www.goodreads.com',tmp_list[i])
        tmp_url1<-gsub('%2B', '+', tmp_url1)
        tmp_content<-read_html(tmp_url1)


        #Step 8 last.col 이라는 class와 bookTitle이라는 id 이용해 데이터  받아들인 후 텍스트만 빼오고 앞 뒤 여백 제거 및
        # 두 칸 이상의 공백을 한칸의 공백으로 변경
        tryCatch({
        book_title<- tmp_content %>% html_nodes('div.last.col') %>% html_nodes('h1#bookTitle') %>% html_text %>% str_trim
        tmp_title<-gsub('  ',' ',book_title)
        trim <- function (x) gsub("^\\s+|\\s+$", "", x)
        tmp_title<-trim(tmp_title)
        }, error= function(e){tmp_title<- NULL})

        #Step 9 bookAuthors라는 id와 authorName__container라는 class 이용해 데이터 받아들인 후 텍스트만 빼오고 앞뒤 공백 제거
        tryCatch({
        tmp_author<-tmp_content %>%  html_nodes('div#bookAuthors')%>%
          html_nodes('div.authorName__container')%>% html_text %>% str_trim
        # 쉼표 제거 후 ','로 구분 되도록 toString 함수 활용
        tmp_author<-gsub(',','',tmp_author)
        tmp_author<-toString(tmp_author)
        }, error= function(e){tmp_author<- NULL})

        #Step 10 ratingValue라는 itemproperties를 이용하여 데이터 받아들인 후 텍스트만 빼오고 앞 뒤 공백 등 필요 없는 문구 제거
        tryCatch({
        tmp_rating<-tmp_content %>% html_nodes('[itemprop=ratingValue]')%>%
          html_text %>% str_trim
        #공백 제거 후 받아들인 문자열을 숫자로 변환
        tmp_rating<-gsub('[[:space:]]','',tmp_rating)
        tmp_rating<-as.numeric(tmp_rating)
        }, error= function(e){tmp_rating<- NULL})

        #Step 11 ratingCOunt라는 itemproperties를 이용하여 데이터 받아들인 후 content라는 속성 빼오기,
        #이미 원하는 형태이므로 따로 필요없는 문자열 제거하지 않았습니다.
        tryCatch({
        tmp_ratingcount<- tmp_content %>% html_nodes('[itemprop=ratingCount]')%>% html_attr('content')
        }, error= function(e){tmp_ratingcount<- NULL})

        #Step 12 reviewCOunt라는 itemproperties를 이용하여 데이터 받아들인 후 content라는 속성 빼오기,
        #이미 원하는 형태이므로 따로 필요없는 문자열 제거하지 않았습니다.
        tryCatch({
        tmp_reviewcount<- tmp_content %>% html_nodes('[itemprop=reviewCount]')%>% html_attr('content')
        }, error= function(e){tmp_reviewcount<- NULL})

        # div로 시작하는 노드 중 readable stacked 라는 class 속성을 가지며 이 노드의 하위 노드 중 span으로 시작하는 노드를 찾아 텍스트만 빼오고
        # 앞 뒤 공백 등 필요 없는 문구 제거, 두 칸 이상의 공백은 한칸의 공백으로 변경
        tryCatch({
          tmp_summary <- tmp_content %>% html_nodes('div.readable.stacked > span') %>%
            html_text %>% str_trim
          tmp_summary<-gsub('\n',' ',tmp_summary)
          tmp_summary<-gsub('\\s+',' ',tmp_summary)
          tmp_summary<-tmp_summary[2]
        }, error = function(e){tmp_summary<-NULL})
        #요약문이 존재하지 않으면 공백으로 간주
        if (is.na(tmp_summary)==TRUE){
          tmp_summary<-' '
        }

        #Step 14
        # 결과들 저장
        good_reads[cnt,1] <- tmp_title
        good_reads[cnt,2] <- tmp_author
        good_reads[cnt,3] <- tmp_rating
        good_reads[cnt,4] <- tmp_ratingcount
        good_reads[cnt,5] <- tmp_reviewcount
        good_reads[cnt,6] <- tmp_summary

        cnt <- cnt+1
      }, error = function(e){print("Invalid conversion, skip the book")})
    }
  }, error = function(e){print("Invalid conversion, skip the page")})
  Sys.sleep(0.1) # 요청 사이에 0.1초 대기
}
#알아보기 쉽도록 데이터 프레임의 각 column 이름 설정
names(good_reads) <- c("Title", "Author", "Rating", "RatingCounts", "ReviewCounts", "Summary")

# 수집 과정에서 사이트는 평점 순으로 책의 순서가 나타나는데, 수집 중에 새로운 평점이 등록되면서
# 순서가 바뀔 수 있고 이러한 과정에서 페이지 끝에 있는 책이 다음 페이지로 넘어가는 등의 변동이 있을 수 있습니다.
# 그리고 이로 인해 같은 책에 대한 정보가 두 번 수집되는 경우가 있어 사이트에서 약간의 변동이 생기면서
# 생성된 중복된 데이터를 unique를 이용해 제거했습니다.
# 또한 같은 이유로 사이트에 변동이 생기는 과정에서 가끔 누락되는 경우가 발생할 수 있어 수집할 때 마다 데이터의 개수에 있어서도 약간의 차이가 존재하게 됩니다.
good_reads<- unique(good_reads)
end <- proc.time()
end - start # 총 소요 시간

# 결과 csv 형태로 저장하기
write.csv(good_reads, file = "books.csv")

#Step 16 여기서 부터 step 17에 해당하는 결과를 만들기 위한 스크랩트 실행이 이루어지도록 코드를 작성했기에 시간 측정을 다시 했습니다.
start <- proc.time() # 웹 스크래핑에 소요되는 시간 측정

#우선 harry potter의 검색 결과 1페이지에 대한 url을 설정 후 키워드에 맞게 변경
url <- 'https://www.goodreads.com/search?page=1&q=harry+potter&qid=ARCHIVED&tab=books'

# 원하는 검색어를 search_keyword 변수에 입력하면 해당 내용을 검색한 페이지에 접근
# 위에서 부터 작동할 때 오류가 발생하지 않도록 임의로 the lord of the rings를 입력
search_keyword<-'the lord of the rings'
url<-modify_url(url, query = list(q = search_keyword))

#Step 17
# 빈 데이터 프레임 생성, cnt 정의
multi_good_reads<-data.frame()
cnt<- 1

#편의상 데이터 수집하는 함수 정의
collecting_data<-function(url){
  # 데이터 수집을 위해 page에 해당하는 숫자를 기준으로 앞부분은 형식이 동일하기에 따로 추출하지 않아도 되고
  # 뒷 부분을 추출하기 위해 &을 기준으로 split 후 앞 부분을 날리고 다시 합치는 방식 사용
  url_splitlist<-strsplit(url,'&')
  url_splitlist<-url_splitlist[[1]][-1]
  url_splitvec<-unlist(url_splitlist)
  url_splitvec<-paste0('&',url_splitvec[1],'&',url_splitvec[2],'&',url_splitvec[3])

  # 검색 결과를 나타내는 url에서 a노드의 속성인 href가 /search?=page= 으로 시작하는 정보들에 대한  text를 받아들이면
  # 2페이지 부터 next까지 중간에 gap을 제외하고 수집 가능. 이후 맨 마지막 항이 next, 그 전 항이 마지막 페이지의 숫자가 담긴 것이므로
  # 전체 길이에서 1을 뺀 값으로 인덱싱을 해서 lastpage에 마지막 페이지의 숫자 부여.
  pagenums <- read_html(url) %>% html_nodes('a[href^="/search?page="]') %>% html_text
  lastpage<-as.numeric(pagenums[length(pagenums)-1])

  # for 문을 이용해 처음부터 마지막 페이지까지 접근, 오류가 생길 것을 위해 여기서 부터 tryCatch 사용
  for (h in 1: lastpage){
    tryCatch({
      tmp_url0<-paste0('https://www.goodreads.com/search?page=',h,url_splitvec)
      # 서적 제목의 링크로 이동할 수 있는 URL 수집
      tmp_list <- read_html(tmp_url0) %>% html_nodes('table.tableList') %>%
        html_nodes('a[href^="/book"]') %>% html_attr('href')
      # tmp_list의 중복되는 데이터 제거
      tmp_list<- unique(tmp_list)

      # 페이지 내의 모든 서적에 접근, 이 때 %2B를 +로 변경
      for (i in 1: length(tmp_list)){
        # 진행 여부를 표시
        cat("Processing ", i, "-th book of ", h, "-th page \n", sep="")
        tryCatch({
          tmp_url1<-paste0('https://www.goodreads.com',tmp_list[i])
          tmp_url1<-gsub('%2B', '+', tmp_url1)
          tmp_content<-read_html(tmp_url1)


          #last col 이라는 class와 bookTitle이라는 id 이용해 책 제목 수집
          tryCatch({
            book_title<- tmp_content %>% html_nodes('div.last.col') %>% html_nodes('h1#bookTitle') %>% html_text %>% str_trim
            #두 글자 이상 공백 한 칸의 공백으로 변경
            tmp_title<-gsub('  ',' ',book_title)
            #제목 앞 뒤 여백 제거
            trim <- function (x) gsub("^\\s+|\\s+$", "", x)
            tmp_title<-trim(tmp_title)
          }, error= function(e){tmp_title<- NULL})

          # bookAuthors라는 id와 authorName__container라는 class 이용해 데이터 받아들인 후 텍스트만 빼오고 앞뒤 공백 제거
          tryCatch({
            tmp_author<-tmp_content %>%  html_nodes('div#bookAuthors')%>%
              html_nodes('div.authorName__container')%>% html_text %>% str_trim
            # 쉼표 제거 후 ','로 구분 되도록 toString 함수 활용
            tmp_author<-gsub(',','',tmp_author)
            tmp_author<-toString(tmp_author)
          }, error= function(e){tmp_author<- NULL})

          # ratingValue라는 itemproperties를 이용하여 데이터 받아들인 후 텍스트만 빼오고 앞 뒤 필요 없는 문구 제거
          tryCatch({
            tmp_rating<-tmp_content %>% html_nodes('[itemprop=ratingValue]')%>%
              html_text %>% str_trim
            #공백 제거 후 받아들인 문자열을 숫자로 변환
            tmp_rating<-gsub('[[:space:]]','',tmp_rating)
            tmp_rating<-as.numeric(tmp_rating)
          }, error= function(e){tmp_rating<- NULL})

          # ratingCount라는 itemproperties를 이용하여 데이터 받아들인 후 content라는 항목에 접근해 평점 개수 가져오기
          # 이미 원하는 형태이므로 따로 필요없는 문자열 제거하지 않았습니다.
          tryCatch({
            tmp_ratingcount<- tmp_content %>% html_nodes('[itemprop=ratingCount]')%>% html_attr('content')
          }, error= function(e){tmp_ratingcount<- NULL})

          # reviewCount라는 itemproperties를 이용하여 데이터 받아들인 후 content라는 항목에 접근해 평점 개수 가져오기
          # 이미 원하는 형태이므로 따로 필요없는 문자열 제거하지 않았습니다.
          tryCatch({
            tmp_reviewcount<- tmp_content %>% html_nodes('[itemprop=reviewCount]')%>% html_attr('content')
          }, error= function(e){tmp_reviewcount<- NULL})

          # readable stacked 라는 class 속성을 가지며 하위 노드 중 span으로 시작하는 노드를 찾아 텍스트만 뺴오고
          # 앞 뒤 공백 등 필요 없는 문구 제거, 두 칸 이상의 공백은 한칸의 공백으로 변경
          tryCatch({
            tmp_summary <- tmp_content %>% html_nodes('div.readable.stacked > span') %>%
              html_text %>% str_trim
            tmp_summary<-gsub('\n',' ',tmp_summary)
            tmp_summary<-gsub('\\s+',' ',tmp_summary)
            tmp_summary<-tmp_summary[2]
          }, error = function(e){tmp_summary<-NULL})
          if (is.na(tmp_summary)==TRUE){
            tmp_summary<-' '
          }

          # 결과들 저장
          # 첫번째 column은 keyword를 저장하도록 설정
          multi_good_reads[cnt,1] <- keyword
          multi_good_reads[cnt,2] <- tmp_title
          multi_good_reads[cnt,3] <- tmp_author
          multi_good_reads[cnt,4] <- tmp_rating
          multi_good_reads[cnt,5] <- tmp_ratingcount
          multi_good_reads[cnt,6] <- tmp_reviewcount
          multi_good_reads[cnt,7] <- tmp_summary

          cnt <- cnt+1
        }, error = function(e){print("Invalid conversion, skip the book")})
      }
    }, error = function(e){print("Invalid conversion, skip the page")})
    Sys.sleep(0.1) # 요청 사이에 0.1초 대기
  }
  return(multi_good_reads)
}

keywords<-c('harry potter','the chronicles of narnia','the lord of the rings')
for (keyword in keywords){
  print(paste0('keyword: <',keyword,'>'))
  # keyword 설정
  search_keyword<-keyword
  #검색 키워드에 맞게 url 설정
  url<-modify_url(url, query = list(q = search_keyword))
  #함수 사용하여 데이터 수집
  multi_good_reads<-rbind(multi_good_reads,collecting_data(url))
  multi_good_reads[cnt,1]<-keyword
}

names(multi_good_reads) <- c('Keyword','Title', "Author", "Rating", "RatingCounts", "ReviewCounts", "Summary")

# 수집 과정에서 사이트는 평점 순으로 책의 순서가 나타나는데, 수집 중에 새로운 평점이 등록되면서
# 순서가 바뀔 수 있고 이러한 과정에서 페이지 끝에 있는 책이 다음 페이지로 넘어가는 등의 변동이 있을 수 있습니다.
# 그리고 이로 인해 같은 책에 대한 정보가 두 번 수집되는 경우가 있어 사이트에서 약간의 변동이 생기면서
# 생성된 중복된 데이터를 unique를 이용해 제거했습니다.
# 또한 같은 이유로 사이트에 변동이 생기는 과정에서 가끔 누락되는 경우가 발생할 수 있어 수집할 때 마다 데이터의 개수에 있어서도 약간의 차이가 존재하게 됩니다.
multi_good_reads<- unique(multi_good_reads)

# 함수 사용 과정에서 데이터 프레임의 첫번째 keyword가 keywords의 마지막 요소로 저장되어 있어서 수정
multi_good_reads[1,1]<-keywords[1]
end <- proc.time()
end - start # 총 소요 시간

# 결과 csv 형태로 저장하기
write.csv(multi_good_reads, file = "multi_books.csv")
