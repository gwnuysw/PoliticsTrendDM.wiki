# 자기가 학습한 내용을 잘 분류하는 모델

글자가 하나짜리인 불용어도 학습에 허용하고 상위 출현률도 제거하지 않은 경우다.

```
#인기 뉴스 학습

pop.docs<-dir(pop.path)
all.pop<-sapply(pop.docs, function(p) get.msg(paste(pop.path,p,sep="/")))
pop.tdm<-get.tdm(all.pop)
pop.matrix<-as.matrix(pop.tdm)
pop.counts<-rowSums(pop.matrix)
pop.df<-data.frame(cbind(names(pop.counts),as.numeric(pop.counts)),stringsAsFactors=FALSE)
names(pop.df)<-c("term", "frequency")
pop.df$frequency<-as.numeric(pop.df$frequency)
pop.occurrence<-sapply(1:nrow(pop.matrix), function(i){
     length(which(pop.matrix[i,]>0))/ncol(pop.matrix)
})
pop.density<-pop.df$frequency/sum(pop.df$frequency)
pop.df<-transform(pop.df, density=pop.density,occurrence=pop.occurrence)
head(pop.df[with(pop.df, order(-occurrence)),], n = 50)

#비인기 뉴스 학습

notpop.docs<-dir(notpop.path)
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
head(notpop.df[with(notpop.df, order(-occurrence)),], n = 50)

#학습 데이터로 분류기 검증

notpoptest.docs <- dir(notpop.path)

poptest.docs <- dir(pop.path)

notpoptest.class <- suppressWarnings(lapply(notpoptest.docs,
  function(p)
  {
   pop.classifier(file.path(notpop.path, p))
  }))


poptest.class <- suppressWarnings(lapply(poptest.docs,
  function(p)
  {
    pop.classifier(file.path(pop.path, p))
  }))

```
![goodselfexcute](https://github.com/gwnuysw/PoliticsTrendDM/blob/master/capture2/goodselfexecute.png?raw=true)

이번엔 자기가 학습한데이터는 제대로 분류한다.

# 검증 데이터 적용

```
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
![goodselfexcuteNotfit](https://github.com/gwnuysw/PoliticsTrendDM/blob/master/capture2/goodselfexecuteNotfit.png?raw=true)

이번엔 검증용데이터를 적용해봤다. 자기 데이터는 잘 분류하면서 검증데이터는 분류하지 못했는데 그 이유는 불용어를 제거하지 않고 상위 출현율도 자르지 않아서 과대적합이 발생한것으로 판단된다.

# 상위 출현율 제거
```
#인기 뉴스 학습


pop.df<-subset(pop.df, pop.df$occurrence<0.5)
head(pop.df[with(pop.df, order(-occurrence)),], n = 50)

#비인기 뉴스 학습


notpop.df<-subset(notpop.df, notpop.df$occurrence<0.5)
head(notpop.df[with(notpop.df, order(-occurrence)),], n = 50)

```

![cuthighoccur](https://github.com/gwnuysw/PoliticsTrendDM/blob/master/capture2/cuthightoccur.png?raw=true)

그래서 이번에 상위 출현율을 제거해 봤다. 결과가 아주 조금 나아 지긴 했지만 의미있는 변화는 아닌것 같다. 여기서 다시 불용어까지 제거하면 [전에 했던거](https://github.com/gwnuysw/PoliticsTrendDM/wiki/%EB%8B%A4%EC%8B%9C%EA%B5%90%EC%9E%AC%EB%A1%9C)랑 똑같아 진다.

# prior변화
```
pop.classifier <-function(path){
  pr.pop<-classify.email(path,pop.df, prior=0.2)
  pr.notpop<-classify.email(path, notpop.df, prior=0.8)
  return(c(pr.notpop, pr.pop, ifelse(pr.pop > pr.notpop, 1, 0)))
}
```
**상위출현율을 자른후 프라이어 2대8적용**

![prior0208](https://github.com/gwnuysw/PoliticsTrendDM/blob/master/capture2/prior0208.png?raw=true)

**상위 출현율 자르지 않고 프라이어 2대 8**

![notcutprior0208]()

```
#인기 뉴스 학습

pop.docs<-dir(pop.path)
all.pop<-sapply(pop.docs, function(p) get.msg(paste(pop.path,p,sep="/")))
pop.tdm<-get.tdm(all.pop)
pop.matrix<-as.matrix(pop.tdm)
pop.counts<-rowSums(pop.matrix)
pop.df<-data.frame(cbind(names(pop.counts),as.numeric(pop.counts)),stringsAsFactors=FALSE)
names(pop.df)<-c("term", "frequency")
pop.df$frequency<-as.numeric(pop.df$frequency)
pop.occurrence<-sapply(1:nrow(pop.matrix), function(i){
     length(which(pop.matrix[i,]>0))/ncol(pop.matrix)
})
pop.density<-pop.df$frequency/sum(pop.df$frequency)
pop.df<-transform(pop.df, density=pop.density,occurrence=pop.occurrence)
pop.df<-subset(pop.df, pop.df$occurrence<0.5)
head(pop.df[with(pop.df, order(-occurrence)),], n = 50)

#비인기 뉴스 학습

notpop.docs<-dir(notpop.path)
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
notpop.df<-subset(notpop.df, notpop.df$occurrence<0.5)
head(notpop.df[with(notpop.df, order(-occurrence)),], n = 50)
```
```
# 그래프 그리기

class.plot <- ggplot(class.df, aes(x = log(Pr.pop), log(Pr.notpop))) +
    geom_point(aes(shape = Type, alpha = 0.5)) +
    geom_abline(intercept = 0, slope = 1) +
    scale_shape_manual(values = c("pop" = 2,
                                  "notpop" = 3),
                       name = "news Type") +
    scale_alpha(guide = "none") +
    xlab("log[Pr(pop)]") +
    ylab("log[Pr(notpop)]") +
    theme_bw() +
    theme(axis.text.x = element_blank(), axis.text.y = element_blank())
ggsave(plot = class.plot,
       filename = file.path("./", "newPopGraph.pdf"),
       height = 10,
       width = 10)
get.results <- function(bool.vector)
{
         results <- c(length(bool.vector[which(bool.vector == FALSE)]) / length(bool.vector),
              length(bool.vector[which(bool.vector == TRUE)]) / length(bool.vector))
 return(results)
}
```
