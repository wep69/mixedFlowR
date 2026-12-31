# Run locally from the package source root after installing the required dependencies.
source("audit/examples_04ABC.R")
a <- mixed_table(m,"factorial",factors=c("A","B","C"),ddf="satterthwaite",language="pt")
b <- mixed_table(g,"factorial",factors=c("A","B","C"),scale="response",test_scale="link",language="pt")
responses <- list(continuous=a,count=b)
wide <- mixed_table(responses,"publication",layout="wide")
long <- mixed_table(responses,"publication",layout="long")
print(wide); print(long); print(attr(wide,"response_notes"))
mixed_table(responses,"publication",layout="wide",format="excel",file="factorial_results.xlsx")
mixed_table(responses,"publication",format="word",file="factorial_results.docx",columns=c("response","A","B","C","estimate","lower","upper","letter_1","letter_2","letter_3"))
mixed_table(m,"contrasts",factor="B",by=c("A","C"),adjust="holm",format="excel",file="contrasts.xlsx")
# Caption and notes escaped in knitr >= 1.52.
print(mixed_table(responses,"publication",format="html",language="en",columns=c("response","A","B","C","estimate","lower","upper","letter_1","letter_2","letter_3")))
