# 초기 설정
```
testPop.path<-"../poptest"
library('tm')
library('KoNLP')
```

# 함수

```
get.msg<-function(path){
   con<-file(path, open="rt", encoding="UTF-8")
   print("--------------------------------------------------------------------------------Start Con------------------------------------------------------------------------------")
   print(head(con))
   text<-readLines(con)
   text<-noquote(text)
   text<-gsub(",","",text)
   text<-gsub("“","",text)
   text<-gsub("”","",text)
   text<-gsub("‘","",text)
   text<-gsub("’","",text)
   text<-gsub("·","",text)
   Noun<-extractNoun(text) //조사 제거
   text<-c(Noun)
   close(con)
   return(paste(text,collapse="\n"))
}
```


```
test.docs<-dir(testPop.path)
all.test<-sapply(test.docs, function(p) get.msg(paste(testPop.path,p,sep="/")))

 get.tdm<-function(doc.vec){
    doc.corpus<-Corpus(VectorSource(doc.vec))
    control<-list(removePunctuation=TRUE, removeNumbers=TRUE, minDocFreq=2)
    doc.dtm<-TermDocumentMatrix(doc.corpus,control)
    return(doc.dtm)
 }

test.tdm<-get.tdm(all.test)

test.matrix <- as.matrix(test.tdm)
print(test.matrix)
```
![testResult](https://github.com/gwnuysw/PoliticsTrendDM/blob/master/capture/testPop.png?raw=true)