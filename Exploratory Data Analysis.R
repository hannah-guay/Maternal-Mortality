
# LIBRARIES #
library(bibliometrix)
library(bibliometrixData)
library(readxl)
library(writexl)
library(reshape2)
library(ggplot2)
library(dplyr)
library(tidyverse)
library(dplyr)
library(viridis)
library(ggridges)
library(wordcloud2)
library(usmap)
library(plotly)
library(hrbrthemes)

# Filtering the Data
Race.and.Discipline <- read.csv("~/Desktop/Individual Study/Race and Discipline - FilteredData.csv")
View(Race.and.Discipline)

filtered <- filter(Race.and.Discipline, Race.and.Discipline$Incl.Excl == 'INCL')
View(filtered)

write_xlsx(
  filtered,
  path = "~/Desktop/Individual Study/Race and Discipline - FilteredData.csv",
  col_names = TRUE
)

Race_Discipline <- read.csv("~/Desktop/Individual Study/Race and Discipline - FilteredData 2.csv")
View(Race_Discipline)

## BIBLIOMETRIX ## 
# Importing data
file <- ("~/Desktop/Individual Study/Race and Discipline - FilteredData 2.csv")

M <- convert2df(file, dbsource = "scopus", format = "csv")

head(M["TC"])

## BIBLIOANALYSIS ##

results <- biblioAnalysis(M, sep = ";")

results

options(width=100)
S <- summary(object = results, k = 10, pause = FALSE)

dominance <- dominance(results, k = 10)

dominance

## TREND TOPICS (ID = SCOPUS Keywords)
fieldByYear(
  M,
  field = "ID",
  timespan = NULL,
  min.freq = 2,
  n.items = 5,
  labelsize = NULL,
  remove.terms = NULL,
  synonyms = NULL,
  dynamic.plot = FALSE,
  graph = TRUE
)

# TREND TOPICS (DE = Author Keywords)
fieldByYear(
  M,
  field = "DE",
  timespan = NULL,
  min.freq = 2,
  n.items = 5,
  labelsize = NULL,
  remove.terms = NULL,
  synonyms = NULL,
  dynamic.plot = FALSE,
  graph = TRUE
)

## REGULAR ANALYSIS ##

# Bar graph of Race Mentioned vs. Not Mentioned
race <- ggplot(Race_Discipline, aes(as.factor(Race_Discipline$race.racism))) +
  geom_bar(fill = "lightblue") +
  xlab('Race Mentioned') +
  ylab('Count') +
  ggtitle('Race Mentioned in Studies',
          subtitle = '0 = Race Not Mentioned | 1 = Race Mentioned')
race

# Dodged bar graph showing evolution of race studies by year
race2 <- ggplot(Race_Discipline, aes(x = Year, fill = as.factor(race.racism))) +
  geom_bar(position = "dodge") +
  xlab('Race Mentioned') +
  ylab('Count') +
  ggtitle('Race Mentioned in Studies',
          subtitle = '0 = Race Not Mentioned | 1 = Race Mentioned') +
  labs(fill = "Race Mentioned")
race2

# Race mentioned by year
race_mentioned_by_year <- ggplot(Race_Discipline, aes(as.factor(Race_Discipline$race.racism), fill=as.factor(Race_Discipline$Year))) +
  geom_bar() +
  xlab('Race Mentioned') +
  ylab('Count') +
  ggtitle('Race Mentioned in Studies',
          subtitle = 'Separated by Year') +
  labs(fill = "Year")
race_mentioned_by_year
# From this plot, you can see that race being mentioned in studies has been slowly increasing and is now about equal studies that do not mention race. 


# Bar graph of discipline
discipline <- ggplot(Race_Discipline, aes(as.factor(Race_Discipline$Discipline))) +
  geom_bar(fill="pink") +
  xlab('Discipline') +
  ylab('Count') +
  ggtitle('Discipline in Studies')
discipline

# Discipline when race is mentioned
race_mentioned <- filter(Race_Discipline, race.racism == '1')
View(race_mentioned)

race_mentioned_discipline <- ggplot(race_mentioned, aes(as.factor(race_mentioned$Discipline))) +
  geom_bar(fill="purple") +
  xlab('Discipline') +
  ylab('Count') +
  ggtitle('Discipline in Race Studies')
race_mentioned_discipline

# Discipline when race is not mentioned
race_not_mentioned <- filter(Race_Discipline, race.racism == '0')

race_not_mentioned_discipline <- ggplot(race_not_mentioned, aes(as.factor(race_not_mentioned$Discipline))) +
  geom_bar(fill="green") +
  xlab('Discipline') +
  ylab('Count') +
  ggtitle('Discipline in Non-Race Studies')
race_not_mentioned_discipline

# Stacked bar graph of discipline separated by year
discipline_mentioned_by_year <- ggplot(Race_Discipline, aes(as.factor(Race_Discipline$Discipline), fill=as.factor(Race_Discipline$Year))) +
  geom_bar() +
  xlab('Race Mentioned') +
  ylab('Count') +
  ggtitle('Discipline in Studies',
          subtitle = 'Separated by Year') +
  labs(fill = "Year")
discipline_mentioned_by_year

## Discipline when race is mentioned vs. not mentioned
discipline_race <- ggplot(Race_Discipline, aes(x = Discipline, fill = as.factor(race.racism))) +
  geom_bar(position = "dodge") +
  xlab('Discipline') +
  ylab('Count') +
  ggtitle('Race Mentioned in Studies',
          subtitle = '0 = Race Not Mentioned | 1 = Race Mentioned') +
  labs(fill = "Race Mentioned")
discipline_race

# Density plots - not sure if they are a great representation
density <- ggplot(data=Race_Discipline, aes(x=Year, group=as.factor(race.racism), fill=as.factor(race.racism))) +
  geom_density(adjust=1.5, alpha=.4) +
  labs(fill = "Race Mentioned") +
  ggtitle('Race Mentioned Density')
density

density3 <- ggplot(data=Race_Discipline, aes(x=Year, group=as.factor(Discipline), fill=as.factor(Discipline))) +
  geom_density(adjust=1.5, alpha=.4) +
  labs(fill = "Discipline") +
  ggtitle('Discipline Density')
density3


# STATE GRAPHS #
state_counts <- table(Race_Discipline$state)
print(state_counts)

Race_Discipline %>%
  count(state)

# plotting map of the US

# have to create new dataframe!

class(states$count)

states$count <- as.numeric(states$count)
View(states)

states <- data.frame(state=c('AK', 'AL', 'AR', 'CA', 'CO', 'CT', 'FL', 'GA', 'HI', 'IA', 'IL', 'IN', 'KY', 'LA', 'MA', 'MD', 'ME', 'MI', 'MN', 'MO', 'MS', 'NC', 'NH', 'NJ', 'NY', 'OH', 'OR', 'PA', 'RI', 'SC', 'TN', 'TX', 'UT', 'VA', 'WA', 'WI'),
                     count=c('1', '7', '3', '76', '6', '3', '8', '12', '1', '1', '8', '2', '1', '4', '26', '13', '1', '9', '4', '6', '1', '5', '3', '5', '35', '13', '4', '11', '1', '7', '6', '22', '9', '1', '7', '6'))
View(states)

map <- plot_usmap(data = states, values = "count", color = "blue") +
  scale_fill_continuous(low = "lightblue", high = "darkblue", name = "Study Count", label = scales::comma) +
  theme(legend.position = "right") +
  ggtitle("Study Count by State")
map

ggplotly(map, tooltip = c("state", "count")) %>%
  layout(title = list(text = "Study Count by State", font = list(size = 18, color = "black")),
         hoverlabel = list(font = list(size = 16)))

# Publication Rate #
publication_rate <- Race_Discipline %>%
  group_by(Year) %>%
  summarize(Count = n())
View(publication_rate)
table(publication_rate)

ggplot(publication_rate, aes(x=Year, y=Count)) +
  geom_line() +
  ggtitle('Publication Rate by Year')

# Citation Rate #
citation_rate <- aggregate(Race_Discipline$Cited.by, list(Race_Discipline$Year), FUN=sum) 
table(citation_rate)
View(citation_rate)

ggplot(citation_rate, aes(x=Group.1, y=x)) +
  geom_line() +
  xlab('Year') + ylab('Number of Citations') +
  ggtitle('Citation Rate by Year')

## MORE ANALYSIS ##


NetMatrix <- biblioNetwork(M, analysis = "co-occurrences", network = "keywords", sep = ";")
net=networkPlot(NetMatrix, normalize="association", n = 30, Title = "Keyword Co-occurrences", type = "fruchterman", size.cex=TRUE, size=20, remove.multiple=F, edgesize = 10, labelsize=5,label.cex=TRUE,label.n=30,edges.min=2)


suppressWarnings(
  CS <- conceptualStructure(M, method="MCA", field="ID", minDegree=5, clust=4, stemming=FALSE, labelsize=15,documents=10)
)




