# 본래 베이즈 정리에 충실하기

```
classifypop.email<-function(path, trpop.df, trnotpop.df, priorpop=0.5,priornotpop=0.5, c = 1e-1){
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
```
![base](https://github.com/gwnuysw/PoliticsTrendDM/blob/master/capture/base.png?raw=true)

`molecule`은 베이즈 정리에서 분자에 해당하고 `denominator`는 분모에 해당합니다.
```
molecule = priorpop*prod(match.popprobs)
denominator = priorpop*prod(match.popprobs)+priornotpop*prod(match.notpopprobs)
```

여기서 분자는 사전확률과 인기글에 해당하는 단어가 출현한 확률의 곱입니다.

```
classifynotpop.email<-function(path, trpop.df, trnotpop.df, priorpop=0.5,priornotpop=0.5, c = 1e-1){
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
```

인기가 있을 확률과 없을 확률을 비교해야 하기 때문에 각각에 경우에 맞는 분류기를 만듭니다.


`classifynotpop`의 분자는 `priornotpop*prod(match.notpopprobs)`이며 `classifypop`의 분자는 `priorpop*prod(match.popprobs)`입니다 사전 확율과 매칭되는 단어만 다를 뿐입니다.

# 검증하기

변경된 함수에 맞게 이전과는 다르게 매개변수를 많이 넘겨주고 호출합니다.

```
poptest.docs<-dir(poptest.path)
poptest.poptest<-sapply(poptest.docs, function(p) classifypop.email(paste(poptest.path, p, sep="/"),trpop.df=pop.df,trnotpop.df=notpop.df))
poptest.notpoptest<-sapply(poptest.docs, function(p) classifynotpop.email(paste(poptest.path,p,sep="/"),trpop.df=pop.df,trnotpop.df=notpop.df))
pop.res<-ifelse(poptest.poptest > poptest.notpoptest,TRUE,FALSE)
summary(pop.res)
```
![fixformularpop](https://github.com/gwnuysw/PoliticsTrendDM/blob/master/capture/fixformularpop.png?raw=true)
```
notpoptest.docs<-dir(notpoptest.path)
notpoptest.poptest<-sapply(notpoptest.docs, function(p) classifypop.email(paste(notpoptest.path, p, sep="/"),trpop.df=pop.df,trnotpop.df=notpop.df))
notpoptest.notpoptest<-sapply(notpoptest.docs, function(p) classifynotpop.email(paste(notpoptest.path,p,sep="/"),trpop.df=pop.df,trnotpop.df=notpop.df))
notpop.res<-ifelse(notpoptest.poptest > notpoptest.notpoptest,TRUE,FALSE)
summary(notpop.res)
```
![fixformularnotpop](https://github.com/gwnuysw/PoliticsTrendDM/blob/master/capture/fixformularnotpop.png?raw=true)

```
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
![fixformnozitergraph](https://github.com/gwnuysw/PoliticsTrendDM/blob/master/capture/fixformnoziter.png?raw=true)

# 상수값을 이용하여 지터링하기

```
classifypop.email<-function(path, trpop.df, trnotpop.df, priorpop=0.5,priornotpop=0.5, c=1e-1){
   msg<-get.msg(path)
   msg.tdm<-get.tdm(msg)
   msg.freq<-rowSums(as.matrix(msg.tdm))

   msg.popmatch<-intersect(names(msg.freq),trpop.df$term)
   msg.notpopmatch<-intersect(names(msg.freq),trnotpop.df$term)
   if(length(msg.popmatch)<1 | (length(msg.notpopmatch)<1)){
     print(msg.freq)
     return (priorpop*c^(length(msg.freq)))
   }
   else{
      match.popprobs<-trpop.df$occurrence[match(msg.popmatch, trpop.df$term)]
      match.notpopprobs<-trnotpop.df$occurrence[match(msg.notpopmatch, trnotpop.df$term)]
      molecule<-priorpop*prod(match.popprobs)*(c^(length(msg.freq)-length(match.popprobs)))
      denominator<-priorpop*prod(match.popprobs)+priornotpop*prod(match.notpopprobs)
      return (molecule/denominator)
   }
}
classifynotpop.email<-function(path, trpop.df, trnotpop.df, priorpop=0.5,priornotpop=0.5, c=1e-1){
   msg<-get.msg(path)
   msg.tdm<-get.tdm(msg)
   msg.freq<-rowSums(as.matrix(msg.tdm))

   msg.popmatch<-intersect(names(msg.freq),trpop.df$term)
   msg.notpopmatch<-intersect(names(msg.freq),trnotpop.df$term)
   if(length(msg.popmatch)<1 | (length(msg.notpopmatch)<1)){
     print(msg.freq)
     return (priornotpop*c^(length(msg.freq)))
   }
   else{
     match.popprobs<-trpop.df$occurrence[match(msg.popmatch, trpop.df$term)]
     match.notpopprobs<-trnotpop.df$occurrence[match(msg.notpopmatch, trnotpop.df$term)]
     molecule<-priornotpop*prod(match.notpopprobs)*(c^(length(msg.freq)-length(match.notpopprobs)))
     denominator<-priorpop*prod(match.popprobs)+priornotpop*prod(match.notpopprobs)
     return (molecule/denominator)
   }
}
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
notpop.False<-subset(class.df, Type=="notpop" & Class=="FALSE")
notpop.FalseCount<-nrow(notpop.False)

notpop.True<-subset(class.df, Type=="notpop" & Class=="TRUE")
notpop.TrueCount<-nrow(notpop.True)

pop.False<-subset(class.df, Type=="pop" & Class=="FALSE")
pop.FalseCount<-nrow(pop.False)

pop.True<-subset(class.df, Type=="pop" & Class=="TRUE")
pop.TrueCount<-nrow(pop.True)
notpop.row <- c(notpop.FalseCount, notpop.TrueCount)

pop.row<-c(pop.FalseCount, pop.TrueCount)

allarticle<-rbind(notpop.row, pop.row)

colnames(allarticle) = c("False", "True")
```

![truefalsefixformziter](https://github.com/gwnuysw/PoliticsTrendDM/blob/master/capture/fixformziteretruefalse.png?raw=true)

# prior 변화주기

**인기있는 뉴스의 사전확률은 0.2, 인기 없는 뉴스의 사전확률은 0.8**
```
pop.classifier <-function(path){
  pr.pop<-classifypop.email(path,pop.df,notpop.df, priorpop=0.2, priornotpop=0.8)
  pr.notpop<-classifynotpop.email(path, pop.df, notpop.df, priorpop=0.2, priornotpop=0.8)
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
notpop.False<-subset(class.df, Type=="notpop" & Class=="FALSE")
notpop.FalseCount<-nrow(notpop.False)

notpop.True<-subset(class.df, Type=="notpop" & Class=="TRUE")
notpop.TrueCount<-nrow(notpop.True)

pop.False<-subset(class.df, Type=="pop" & Class=="FALSE")
pop.FalseCount<-nrow(pop.False)

pop.True<-subset(class.df, Type=="pop" & Class=="TRUE")
pop.TrueCount<-nrow(pop.True)
notpop.row <- c(notpop.FalseCount, notpop.TrueCount)

pop.row<-c(pop.FalseCount, pop.TrueCount)

allarticle<-rbind(notpop.row, pop.row)

colnames(allarticle) = c("False", "True")
```
![fixformdifpriortruefalse](https://github.com/gwnuysw/PoliticsTrendDM/blob/master/capture/0208priortruefalse.png?raw=true)


**인기 있는 뉴스 사전확률 0.3 인기 없는 뉴스 사전확률 0.7**

```
pop.classifier <-function(path){
  pr.pop<-classifypop.email(path,pop.df,notpop.df, priorpop=0.3, priornotpop=0.7)
  pr.notpop<-classifynotpop.email(path, pop.df, notpop.df, priorpop=0.3, priornotpop=0.7)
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
notpop.False<-subset(class.df, Type=="notpop" & Class=="FALSE")
notpop.FalseCount<-nrow(notpop.False)

notpop.True<-subset(class.df, Type=="notpop" & Class=="TRUE")
notpop.TrueCount<-nrow(notpop.True)

pop.False<-subset(class.df, Type=="pop" & Class=="FALSE")
pop.FalseCount<-nrow(pop.False)

pop.True<-subset(class.df, Type=="pop" & Class=="TRUE")
pop.TrueCount<-nrow(pop.True)
notpop.row <- c(notpop.FalseCount, notpop.TrueCount)

pop.row<-c(pop.FalseCount, pop.TrueCount)

allarticle<-rbind(notpop.row, pop.row)

colnames(allarticle) = c("False", "True")
```

![0.70.3priortruefalse](https://github.com/gwnuysw/PoliticsTrendDM/blob/master/capture/0703priortruefalse.png?raw=true)

![0.70.3priorgraph](https://github.com/gwnuysw/PoliticsTrendDM/blob/master/capture/0703priorgraph.png?raw=true)

# 지터링 없이 prior변경하기

각 `classifypop, classifynotpop`함수에서 `molecule`에 지터링 부분을 지웠습니다.
```
classifypop.email<-function(path, trpop.df, trnotpop.df, priorpop=0.5,priornotpop=0.5, c=1e-1){
   msg<-get.msg(path)
   msg.tdm<-get.tdm(msg)
   msg.freq<-rowSums(as.matrix(msg.tdm))

   msg.popmatch<-intersect(names(msg.freq),trpop.df$term)
   msg.notpopmatch<-intersect(names(msg.freq),trnotpop.df$term)
   if(length(msg.popmatch)<1 | (length(msg.notpopmatch)<1)){
     print(msg.freq)
     return (priorpop*c^(length(msg.freq)))
   }
   else{
      match.popprobs<-trpop.df$occurrence[match(msg.popmatch, trpop.df$term)]
      match.notpopprobs<-trnotpop.df$occurrence[match(msg.notpopmatch, trnotpop.df$term)]
      molecule<-priorpop*prod(match.popprobs)
      denominator<-priorpop*prod(match.popprobs)+priornotpop*prod(match.notpopprobs)
      return (molecule/denominator)
   }
}
classifynotpop.email<-function(path, trpop.df, trnotpop.df, priorpop=0.5,priornotpop=0.5, c=1e-1){
   msg<-get.msg(path)
   msg.tdm<-get.tdm(msg)
   msg.freq<-rowSums(as.matrix(msg.tdm))

   msg.popmatch<-intersect(names(msg.freq),trpop.df$term)
   msg.notpopmatch<-intersect(names(msg.freq),trnotpop.df$term)
   if(length(msg.popmatch)<1 | (length(msg.notpopmatch)<1)){
     print(msg.freq)
     return (priornotpop*c^(length(msg.freq)))
   }
   else{
     match.popprobs<-trpop.df$occurrence[match(msg.popmatch, trpop.df$term)]
     match.notpopprobs<-trnotpop.df$occurrence[match(msg.notpopmatch, trnotpop.df$term)]
     molecule<-priornotpop*prod(match.notpopprobs)
     denominator<-priorpop*prod(match.popprobs)+priornotpop*prod(match.notpopprobs)
     return (molecule/denominator)
   }
}
pop.classifier <-function(path){
  pr.pop<-classifypop.email(path,pop.df,notpop.df, priorpop=0.3, priornotpop=0.7)
  pr.notpop<-classifynotpop.email(path, pop.df, notpop.df, priorpop=0.3, priornotpop=0.7)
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
notpop.False<-subset(class.df, Type=="notpop" & Class=="FALSE")
notpop.FalseCount<-nrow(notpop.False)

notpop.True<-subset(class.df, Type=="notpop" & Class=="TRUE")
notpop.TrueCount<-nrow(notpop.True)

pop.False<-subset(class.df, Type=="pop" & Class=="FALSE")
pop.FalseCount<-nrow(pop.False)

pop.True<-subset(class.df, Type=="pop" & Class=="TRUE")
pop.TrueCount<-nrow(pop.True)
notpop.row <- c(notpop.FalseCount, notpop.TrueCount)

pop.row<-c(pop.FalseCount, pop.TrueCount)

allarticle<-rbind(notpop.row, pop.row)

colnames(allarticle) = c("False", "True")
```

![0703whitoutziter](https://github.com/gwnuysw/PoliticsTrendDM/blob/master/capture/0703withoutziter.png?raw=true)

![0703whitoutzitergraph](https://github.com/gwnuysw/PoliticsTrendDM/blob/master/capture/0703withoutzitergraph.png?raw=true)

그래프만 보기 좋아질뿐 실질적으로 분류기의 차이는 없었습니다.
