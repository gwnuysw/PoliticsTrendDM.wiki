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
classify.email<-function(path, training.df, prior=0.5, c=1e-1){
   msg<-get.msg(path)
   msg.tdm<-get.tdm(msg)
   msg.freq<-rowSums(as.matrix(msg.tdm))
   msg.match<-intersect(names(msg.freq),training.df$term)

   if(length(msg.match)<1){
     print("this is match less than 1")
      print(prior*c^(length(msg.freq)))
      return (prior*c^(length(msg.freq)))
   }
   else{
      match.probs<-training.df$occurrence[match(msg.match, training.df$term)]
      return (prior*sum(match.probs)*c^(length(msg.freq)-length(msg.match)))
   }
}

print("prior")
print(prior)
print("sum")
print(sum(match.probs))
print("length freq")
print(length(msg.freq))
print("length match")
print(length(msg.match))
print("base")



print("This is match more than 1")

print("prod")
print(prod(match.probs))




print(head(msg.match))


classify.email(paste(pop.path, pop.docs, sep="/"), training.df=pop.df)
![testResult](https://github.com/gwnuysw/PoliticsTrendDM/blob/master/capture/testPop.png?raw=true)

spam.path<-"./data/spam/"
spam2.path<-"./data/spam_2/"
easyham.path<-"./data/easy_ham"
easyham2.path<-"./data/easy_ham_2"
hardham.path<-"./data/hard_ham"
hardham2.path<-"./data/hard_ham_2/"

easyham.docs<-dir(easyham.path)
easyham.docs<-easyham.docs[which(easyham.docs!="cmds")]
all.easyham<-sapply(easyhamocs, function(p) get.msg(paste(easyham.path,p,sep="/")))
easyham.tdm<-get.tdm(all.easyham)
easyham.matrix <- as.matrix(easyham.tdm)

easyham.counts<-rowSums(easyham.matrix)
easyham.df<-data.frame(cbind(names(easyham.counts),as.numeric(easyham.counts)),stringsAsFactors=FALSE)
names(easyham.df)<-c("term", "frequency")
easyham.df$frequency<-as.numeric(easyham.df$frequency)
easyham.occurrence<-sapply(1:nrow(easyham.matrix), function(i){
   length(which(spam.matrix[i,]>0))/ncol(spam.matrix)
})
easyham.density<-easyham.df$frequency/sum(easyham.df$frequency)
easyham.df<-transform(easyham.df, density=easyham.density,occurrence=easyham.occurrence)



get.msg<-function(path){
    con<-file(path, open="rt", encoding="latin1")
    text<-readLines(con)
    msg<-text[seq(which(text=="")[1]+1,length(text),1)]
    close(con)
    return(paste(msg,collapse="\n"))
 }

 hardham.docs<-dir(hardham.path)
hardham.docs<-hardham.docs[which(hardham.docs!="cmds")]
hardham.spamtest<-sapply(hardham.docs, function(p) classify.email(paste(hardham.path,p,sep="/"),training.df=spam.df))
hardham.hamtest<-sapply(hardham.docs, function(p) classify.email(paste(hardham.path,p,sep="/"),training.df=easyham.df))
hardham.res<-ifelse(harham.spamtest > hardham.hamtest,TRUE,FALSE)
summary(hardham.res)


spam2.path<-"./data/spam_2/"

spam.docs<-dir(spam2.path)
spam.docs<-spam.docs[which(spam.docs!="cmds")]
spam.spamtest<-sapply(spam.docs, function(p) classify.email(paste(spam2.path,p,sep="/"),training.df=spam.df))


spam.path<-"../first/ML_for_Hackers-master/03-Classification/data/spam/"



pop.df<-subset(pop.df, pop.df$occurrence<0.05)
head(a[with(a, order(-occurrence)),], n =50)
