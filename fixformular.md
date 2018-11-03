# 본래 베이즈 정리에 충실하기

```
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
```
![base](https://github.com/gwnuysw/PoliticsTrendDM/blob/master/capture/base.png?raw=true)

`molecule`은 베이즈 정리에서 분자에 해당하고 `denominator`는 분모에 해당합니다.
```
molecule = priorpop*prod(match.popprobs)
denominator = priorpop*prod(match.popprobs)+priornotpop*prod(match.notpopprobs)
```

여기서 분자는 사전확률과 인기글에 해당하는 단어가 출현한 확률의 곱입니다.

```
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
![fixformularpop](https://github.com/gwnuysw/PoliticsTrendDM/blob/master/capture/fixformularnotpop.png?raw=true)
```
notpoptest.docs<-dir(notpoptest.path)
notpoptest.poptest<-sapply(notpoptest.docs, function(p) classifypop.email(paste(notpoptest.path, p, sep="/"),trpop.df=pop.df,trnotpop.df=notpop.df))
notpoptest.notpoptest<-sapply(notpoptest.docs, function(p) classifynotpop.email(paste(notpoptest.path,p,sep="/"),trpop.df=pop.df,trnotpop.df=notpop.df))
notpop.res<-ifelse(notpoptest.poptest > notpoptest.notpoptest,TRUE,FALSE)
summary(notpop.res)
```
![fixformularnotpop](https://github.com/gwnuysw/PoliticsTrendDM/blob/master/capture/fixformularpop.png?raw=true)
