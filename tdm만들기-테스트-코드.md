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

pop.docs<-dir(pop.path)
pop.poptest<-sapply(pop.docs, function(p) classify.email(paste(pop.path, p, sep="/"),training.df=pop.df))
pop.notpoptest<-sapply(pop.docs, function(p) classify.email(paste(pop.path,p,sep="/"),training.df=notpop.df))
pop.res<-ifelse(pop.poptest > pop.notpoptest,TRUE,FALSE)
summary(pop.res)

notpop.docs<-dir(notpop.path)
notpop.poptest<-sapply(notpop.docs, function(p) classify.email(paste(notpop.path, p, sep="/"),training.df=pop.df))
notpop.notpoptest<-sapply(notpop.docs, function(p) classify.email(paste(notpop.path,p,sep="/"),training.df=notpop.df))
notpop.res<-ifelse(notpop.poptest > notpop.notpoptest,TRUE,FALSE)
summary(notpop.res)

 print(head(names(msg.freq)))
classifypop.email<-function(path, trpop.df, trnotpop.df, priorpop=0.5,priornotpop=0.5, c=1e-2){
   msg<-get.msg(path)
   msg.tdm<-get.tdm(msg)
   msg.freq<-rowSums(as.matrix(msg.tdm))

   msg.popmatch<-intersect(names(msg.freq),trpop.df$term)
   msg.notpopmatch<-intersect(names(msg.freq),trnotpop.df$term)
   print(length(msg.freq))
   if(length(msg.popmatch)<1 | (length(msg.notpopmatch)<1)){
     print(msg.freq)
     return (priorpop*c^(length(msg.freq)))
   }
   else{
      match.popprobs<-trpop.df$occurrence[match(msg.popmatch, trpop.df$term)]
      match.notpopprobs<-trnotpop.df$occurrence[match(msg.notpopmatch, trnotpop.df$term)]
      molecule<-priorpop*prod(match.popprobs)
      denominator<-priorpop*prod(match.popprobs)+priornotpop*prod(match.notpopprobs)
      print("pop prior")
      print(molecule/denominator)
      return (molecule/denominator)
   }
}
classifynotpop.email<-function(path, trpop.df, trnotpop.df, priorpop=0.5,priornotpop=0.5, c=1e-2){
   msg<-get.msg(path)
   msg.tdm<-get.tdm(msg)
   msg.freq<-rowSums(as.matrix(msg.tdm))

   msg.popmatch<-intersect(names(msg.freq),trpop.df$term)
   msg.notpopmatch<-intersect(names(msg.freq),trnotpop.df$term)
   print(length(msg.freq))
   if(length(msg.popmatch)<1 | (length(msg.notpopmatch)<1)){
     print(msg.freq)
     return (priornotpop*c^(length(msg.freq)))
   }
   else{
     match.popprobs<-trpop.df$occurrence[match(msg.popmatch, trpop.df$term)]
     match.notpopprobs<-trnotpop.df$occurrence[match(msg.notpopmatch, trnotpop.df$term)]
     molecule<-priornotpop*prod(match.notpopprobs)
     denominator<-priorpop*prod(match.popprobs)+priornotpop*prod(match.notpopprobs)
     print("notpop prior")
     print(molecule/denominator)
     return (molecule/denominator)
   }
}

poptest.docs<-dir(poptest.path)
poptest.poptest<-sapply(poptest.docs, function(p) classifypop.email(paste(poptest.path, p, sep="/"),trpop.df=pop.df,trnotpop.df=notpop.df))
poptest.notpoptest<-sapply(poptest.docs, function(p) classifynotpop.email(paste(poptest.path,p,sep="/"),trpop.df=pop.df,trnotpop.df=notpop.df))
pop.res<-ifelse(poptest.poptest > poptest.notpoptest,TRUE,FALSE)
summary(pop.res)

notpoptest.docs<-dir(notpoptest.path)
notpoptest.poptest<-sapply(notpoptest.docs, function(p) classifypop.email(paste(notpoptest.path, p, sep="/"),trpop.df=pop.df,trnotpop.df=notpop.df))
notpoptest.notpoptest<-sapply(notpoptest.docs, function(p) classifynotpop.email(paste(notpoptest.path,p,sep="/"),trpop.df=pop.df,trnotpop.df=notpop.df))
notpop.res<-ifelse(notpoptest.poptest > notpoptest.notpoptest,TRUE,FALSE)
summary(notpop.res)

pop.classifier <-function(path){
  pr.pop<-classifypop.email(path,pop.df,notpop.df, priorpop=0.5, priornotpop=0.5)
  pr.notpop<-classifynotpop.email(path, pop.df, notpop.df, priorpop=0.5, priornotpop=0.5)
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
