Welcome to the PublicBigdataAnalysis wiki!
#encoded in UTF-8. 
library(tidyverse)
library(stringr)
library(ggmap)
mykey = ''#removed
register_google(key=mykey)

libd = read.csv('utf_library_data.csv')
libd = libd %>% select(1:4, '위도', '경도')
colnames(libd) = c('name', 'region1', 'region2','type', 'liblat', 'liblon')
libd = filter(libd, libd$type=='공공도서관')
libd$region2 = ifelse(libd$region2 == '서울특별시 도봉구', '도봉구', libd$region2)
libd$region2 = ifelse(libd$region2 == '청주시 청원구', '청주시', libd$region2)
libd = libd %>% mutate(region2 = str_replace(region2, "(.*)\\s.*", "\\1")) %>%
  mutate(region = paste(region1, region2, sep='')) %>% select(-type)
libd$region2 = ifelse(libd$region2 == "없음", NA, libd$region2)
libd$region = ifelse(libd$region == "세종특별자치시없음", "세종특별자치시", libd$region)
libd$region2 = ifelse(str_sub(libd$region, start=1,end=7)=='세종특별자치시',
                      '세종특별자치시', libd$region2)

reginf = libd %>% select(region, region1, region2) %>% unique()

region1 = c('강원도','경기도','경상남도','경상북도','광주광역시','대구광역시',
            '대전광역시','부산광역시','서울특별시','세종특별자치시','울산광역시','인천광역시',
            '전라남도','전라북도','제주특별자치도','충청남도','충청북도')
r = c('강원','경기','경남','경북','광주','대구','대전','부산','서울','세종','울산','인천',
      '전남','전북','제주','충남','충북')
d = data.frame(region1, r) 

incd = read.csv('utf_income_data.csv')
colnames(incd) = c('date', 'region', 'inc')
incd = select(incd, region, inc)

stdd = read.csv('std_data.csv')
stdd = stdd[-c(1,2),] 
colnames(stdd)=c('r','region2','scl','p')
stdd$region2 = ifelse(stdd$region2=='세종시','세종특별자치시', stdd$region2)
stdd = stdd %>% filter(region2!='소계') %>% filter(scl=='소계') %>% 
  left_join(d, by='r') %>% select(-c(scl, r)) %>%
  mutate(region = paste(region1, region2, sep='')) 
stdd$region = ifelse(str_sub(stdd$region, start=1,end=7)=='세종특별자치시',
                    '세종특별자치시', stdd$region)
stdd$region = stdd$region %>% str_replace(" ", "")
stdd$p = stdd$p %>% str_replace(",", "") %>% as.numeric()

schd = read.csv('school_data.csv')
schd = schd %>% select('학교명', '위도', '경도', '소재지지번주소')
colnames(schd) = c('scname','sclat','sclon', 'adr')
schd$region = str_split(schd$adr, "\\s+") %>% 
  map_chr(~ str_c(.x[1:2], collapse = " ")) %>%
  str_replace(" ", "")
schd$region = ifelse(str_sub(schd$region, start=1,end=7)=='세종특별자치시',
                     '세종특별자치시', schd$region)

schd = select(schd, 'scname', 'region', 'sclat', 'sclon') %>% left_join(reginf) %>% unique()

dta1 = left_join(stdd, libd, by=c('region', 'region1','region2'))
dta2 = left_join(schd, stdd, by=c('region', 'region1', 'region2'))

dist0 <-left_join(dta1, dta2, by = c('region',"region1"), multiple='all') %>%
  group_by(region, region1, scname, sclat, sclon) %>%
  summarize(min_distance = min(dist(rbind(c(liblon, liblat), c(sclon, sclat)))))

# region 별로 평균 거리 계산
dist1 <- dist0 %>%
  group_by(region1) %>% 
  summarize(avg_distance = mean(min_distance[min_distance<50], na.rm=T))
dist2 <- dist0 %>%
  group_by(region1,region) %>%
  summarize(avg_distance = mean(min_distance, na.rm=T))

nlib = dta1 %>% select(region, region1, p) %>% group_by(region) %>%
  count(region) %>% ungroup() %>%
  left_join(stdd, by='region') %>% 
  mutate(lperp = n/(p/1000)) %>% left_join(reginf)

nsch = dta2 %>% group_by(region) %>% count(region) %>% 
  left_join(stdd, by='region') %>% mutate(sperp = n/(p/1000)) %>%
  select(region, n, sperp) %>% left_join(reginf)

dta = left_join(nsch, nlib, by=c('region'='region', 'region1', 'region2')) %>% mutate(lpers = n.y/n.x) %>% 
  left_join(dist1, by=c('region1')) 

sn = read.csv('sooneng_data.csv')
gc()

regsn = reginf %>% left_join(dta, by=c('region'='region', 'region1'='region1'))%>% unique() %>%
  group_by(region1) %>% mutate(mlps = mean(lpers, na.rm=T), mlpp = mean(lperp, na.rm=T), mspp=mean(sperp,na.rm=T)) %>% 
  select(region1, mlpp, mspp, mlps, avg_distance)  %>% arrange(desc(mlps)) %>%
  left_join(sn, by=c('region1')) %>% na.omit() %>% unique()


for (i in region1){
  p1 <- get_googlemap(i, zoom=10, type='terrain') %>% ggmap
  print(p1 + geom_point(data = dta2, aes(x = sclon, y = sclat), color='#AA2323', size=5)+
          geom_point(data=dta1, aes(x=liblon, y=liblat), color='#24AA24', size=3))
}
summary(lm(국어평균~avg_distance+I(avg_distance^2), data=regsn))

p1 <- get_googlemap("부산광역시", zoom=10, maptype = 'terrain') %>% ggmap

p1 + geom_point(data = dta1, aes(x = liblon, y = liblat), color='#AA2323', size=5) +
  geom_point(data=dta2, aes(x=sclon, y=sclat), color='#23AA23', size=3)

ggplot(data=regsn)+
  geom_point(aes(x=mlpp, y=국어평균), color='#DD4444', size=3)+
  geom_point(aes(x=mlps, y=국어평균), color='#44DD44', size=3)+
  geom_point(aes(x=avg_distance, y=국어평균), color='#5050CC', size=3)+
  labs(x="R=학생 천 명당 도서관, G=학교 1개당 도서관, B=거리",
       y='국어 성적 평균')+theme_classic()
  