echo "### JUDGE DIRECTORY START ###"
Rscript judge_directory_production.R && \
echo "### JUDGE DIRECTORY END. CASE START ###"
Rscript case.R && \
echo "### CASE END. PROCEEDING START ###"
Rscript proceeding.R && \ 
echo "### PROCEEDING. ASYLUM CASE START ###"
Rscript asylum_case.R && \
echo "### ASYLUM CASE END. ASYLUM APPLICATION START ###"
Rscript asylum_application.R && \ 
echo "### ASYLUM APPLICATION END. APPEAL START ###"
Rscript appeal.R && \
echo "### APPEAL END. HEARINGS START ###"
Rscript hearings.R \
echo "### HEARINGS END ###"