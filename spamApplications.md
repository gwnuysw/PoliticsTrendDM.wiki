
# 파일 경로 설정 라이브러리 설정

```
pop.path<-"../colectedData/pop"
notpop.path<-"../colectedData/notpop"
poptest.path<-"../colectedData/poptest"
notpoptest.path<-"../colectedData/notpoptest"

library(ggplot2)
library(tm)
library(KoNLP)

//install.packages('KoNLP') 설치가 필요한 경우만 실행
//install.packages('tm')
```
**특히 KoNLP설치하는데 문제가 있다면 R을 관리자 권한(sudo)로 실행해서 설치해볼것!!**

# get.msg함수 수정 후 인기있는 문서 읽기

```
get.msg<-function(path){
   con<-file(path, open="rt", encoding="UTF-8")
   print("--------------------------------------------------------------------------------Start Con------------------------------------------------------------------------------")
   print(head(con, n=10))
   text<-readLines(con)
   text<-noquote(text)
   text<-gsub(",","",text)
   text<-gsub("“","",text)
   text<-gsub("”","",text)
   text<-gsub("‘","",text)
   text<-gsub("’","",text)
   text<-gsub("·","",text)
   text<-gsub("ᄮix","",text)
   text<-gsub("곸쑝濡","",text)
   text<-gsub("있다”고","",text)
   text<-gsub("湲곗옄","",text)
   text<-gsub("寃껋쑝濡","",text)
   text<-gsub("寃껋씠","",text)
   Noun<-extractNoun(text)
   text<-c(Noun)
   close(con)
   return(paste(text,collapse="\n"))
}
```
문서를 열어서 조사와 따옴표 쉽표 따위를 모두 제거해주는 함수 입니다.

```
pop.docs<-dir(pop.path)
all.pop<-sapply(pop.docs, function(p) get.msg(paste(pop.path,p,sep="/")))

 get.tdm<-function(doc.vec){
    doc.corpus<-Corpus(VectorSource(doc.vec))
    control<-list(removePunctuation=TRUE, removeNumbers=TRUE, minDocFreq=2)
    doc.dtm<-TermDocumentMatrix(doc.corpus,control)
    return(doc.dtm)
 }

pop.tdm<-get.tdm(all.pop)

pop.matrix <- as.matrix(pop.tdm)
print(pop.matrix)
```
디렉토리에 있는 모든 텍스프 파일에 getmsg함수를 이용하고 말뭉치를 만들어냅니다.

![tdm](https://github.com/gwnuysw/PoliticsTrendDM/blob/master/capture/printPopMatrix.png?raw=true)

# 인기있는 글 베이즈 분류 학습시키기
```
pop.counts<-rowSums(pop.matrix)

pop.df<-data.frame(cbind(names(pop.counts),as.numeric(pop.counts)),stringsAsFactors=FALSE)

names(pop.df)<-c("term", "frequency")
pop.df$frequency<-as.numeric(pop.df$frequency)

pop.occurrence<-sapply(1:nrow(pop.matrix), function(i){
     length(which(pop.matrix[i,]>0))/ncol(pop.matrix)
})

pop.density<-pop.df$frequency/sum(pop.df$frequency)
pop.df<-transform(pop.df, density=pop.density,occurrence=pop.occurrence)
pop.df <- subset(pop.df, nchar(term) >= 3)
head(pop.df[with(pop.df, order(-occurrence)),], n = 50)
```
<<<<<<< HEAD:spamApplications.markdown
## 한 글자는 제외한 경우
![poporderoccurrence, word>=2](https://github.com/gwnuysw/PoliticsTrendDM/blob/master/capture/poporderoccurrence.png?raw=true)

## 두 글자 까지 제외한 경우
![poporderoccurrence, word>=3](https://github.com/gwnuysw/PoliticsTrendDM/blob/master/capture/poporderoccurword3.png?raw=true)

=======
![densityOccurence](https://github.com/gwnuysw/PoliticsTrendDM/blob/master/capture/PopdensityOccurence.png?raw=true)
>>>>>>> 1aaa0eaddf3c3ed59aa32bbdb8c526839fd4b145:spamApplications.md

# 인기 없는 글 베이즈 분류 학습시키기
```
notpop.docs<-dir(notpop.path)
notpop.docs<-notpop.docs[which(notpop.docs!="cmds")]
all.notpop<-sapply(notpop.docs, function(p) get.msg(paste(notpop.path,p,sep="/")))
notpop.tdm<-get.tdm(all.notpop)
notpop.matrix <- as.matrix(notpop.tdm)
notpop.counts<-rowSums(notpop.matrix)
notpop.df<-data.frame(cbind(names(notpop.counts),as.numeric(notpop.counts)),stringsAsFactors=FALSE)
names(notpop.df)<-c("term", "frequency")
notpop.df$frequency<-as.numeric(notpop.df$frequency)
notpop.occurrence<-sapply(1:nrow(notpop.matrix), function(i){
   length(which(notpop.matrix[i,]>0))/ncol(notpop.matrix)
})
notpop.density<-notpop.df$frequency/sum(notpop.df$frequency)
notpop.df<-transform(notpop.df, density=notpop.density,occurrence=notpop.occurrence)
notpop.df <- subset(notpop.df, nchar(term) >= 3)
head(notpop.df[with(notpop.df, order(-occurrence)),], n = 50)
```
## 한 글자는 제외한 경우

![notpopoccurence](https://github.com/gwnuysw/PoliticsTrendDM/blob/master/capture/notpoporderoccurrence.png?raw=true)

## 두 글자 까지 제외한 경우

![notpopoccurenceword3](https://github.com/gwnuysw/PoliticsTrendDM/blob/master/capture/notpoporderoccurword3.png?raw=true)
# 검증하기
```
classify.email<-function(path, training.df, prior=0.5, c=1e-6){
   msg<-get.msg(path)
   msg.tdm<-get.tdm(msg)
   msg.freq<-rowSums(as.matrix(msg.tdm))
   msg.match<-intersect(names(msg.freq),training.df$term)
   if(length(msg.match)<1){
      return (prior*c^(length(msg.freq)))
   }
   else{
      match.probs<-training.df$occurrence[match(msg.match, training.df$term)]
      return (prior*prod(match.probs)*c^(length(msg.freq)-length(msg.match)))
   }
}
```
# 학습하지 않은 인기글에 분류기 실행해보기
```
  poptest.docs<-dir(poptest.path)
  poptest.poptest<-sapply(poptest.docs, function(p) classify.email(paste(poptest.path, p, sep="/"),training.df=pop.df))
  poptest.notpoptest<-sapply(poptest.docs, function(p) classify.email(paste(poptest.path,p,sep="/"),training.df=notpop.df))
  pop.res<-ifelse(poptest.poptest > poptest.notpoptest,TRUE,FALSE)
  summary(pop.res)
```
## 한 글자를 제외한 경우
![result1](https://github.com/gwnuysw/PoliticsTrendDM/blob/master/capture/result1.png?raw=true)
## 두 글자까지 제외한 경우
![pop.resword3](https://github.com/gwnuysw/PoliticsTrendDM/blob/master/capture/popresword3.png?raw=true)

# 학습하지 않은 인기 없는글에 분류기 실행해보기
```
<<<<<<< HEAD:spamApplications.markdown
notpoptest.docs<-dir(notpoptest.path)
notpoptest.poptest<-sapply(notpoptest.docs, function(p) classify.email(paste(notpoptest.path, p, sep="/"),training.df=pop.df))
notpoptest.notpoptest<-sapply(notpoptest.docs, function(p) classify.email(paste(notpoptest.path,p,sep="/"),training.df=notpop.df))
notpop.res<-ifelse(notpoptest.poptest > notpoptest.notpoptest,TRUE,FALSE)
summary(notpop.res)
=======
realPop.docs<-dir(testPop.path)
realPop.poptest<-sapply(testPop.docs, function(p) classify.email(paste(testPop.path,p,sep="/"),training.df=pop.df))  //문제발생 10/24
realPop.notpoptest<-sapply(realPop.docs, function(p) classify.email(paste(realPop.path,p,sep="/"),training.df=notPop.df))
Pop.res<-ifelse(realPop.poptest > realpop.notpoptest,TRUE,FALSE)
summary(realPop.res)
>>>>>>> 1aaa0eaddf3c3ed59aa32bbdb8c526839fd4b145:spamApplications.md
```
## 한 글자를 제외한 경우

![notpopres](https://github.com/gwnuysw/PoliticsTrendDM/blob/master/capture/notpopres.png?raw=true)
## 두 글자까지 제외한 경우

![notpopresword3](https://github.com/gwnuysw/PoliticsTrendDM/blob/master/capture/notpopresword3.png?raw=true)
# 학습하지 않은 인기글, 인기없는글에 분류기 검증

```
pop.classifier <-function(path){
  pr.pop<-classify.email(path,pop.df)
  pr.notpop<-classify.email(path, notpop.df)
  return(c(pr.pop, pr.notpop, ifelse(pr.pop > pr.notpop, 1, 0)))
}

notpoptest.docs <- dir(notpoptest.path)

poptest.docs <- dir(poptest.path)

notpoptest.class <- suppressWarnings(lapply(notpoptest.docs,
  function(p)
  {
   pop.classifier(file.path(notpoptest.path, p))
  }))


poptest.class <- suppressWarnings(lapply(poptest.docs,
  function(p)
  {
    pop.classifier(file.path(poptest.path, p))
  }))

notpoptest.matrix <- do.call(rbind, notpoptest.class)
notpoptest.final <- cbind(notpoptest.matrix, "notpop")


poptest.matrix <- do.call(rbind, poptest.class)
poptest.final <- cbind(poptest.matrix, "pop")

class.matrix <- rbind(notpoptest.final, poptest.final)
class.df <- data.frame(class.matrix, stringsAsFactors = FALSE)
names(class.df) <- c("Pr.notpop" ,"Pr.pop", "Class", "Type")
class.df$Pr.pop <- as.numeric(class.df$Pr.pop)
class.df$Pr.notpop <- as.numeric(class.df$Pr.notpop)
class.df$Class <- as.logical(as.numeric(class.df$Class))
class.df$Type <- as.factor(class.df$Type)
```

# 뉴스 종류별 긍정오류, 부정오류 계산하기

```
notpop.False<-subset(class.df, Type=="notpop" & Class=="FALSE")
notpop.FalseCount<-nrow(notpop.False)

notpop.True<-subset(class.df, Type=="notpop" & Class=="TRUE")
notpop.TrueCount<-nrow(notpop.True)

pop.False<-subset(class.df, Type=="pop" & Class=="FALSE")
pop.FalseCount<-nrow(pop.False)

pop.True<-subset(class.df, Type=="pop" & Class=="TRUE")
pop.TrueCount<-nrow(pop.True)
```


```
notpop.row <- c(notpop.FalseCount, notpop.TrueCount)

pop.row<-c(pop.FalseCount, pop.TrueCount)

allarticle<-rbind(notpop.row, pop.row)

colnames(allarticle) = c("False", "True")
```

![allArticlefalsetrue](https://github.com/gwnuysw/PoliticsTrendDM/blob/master/capture/allArticlefalsetrue.png?raw=true)
