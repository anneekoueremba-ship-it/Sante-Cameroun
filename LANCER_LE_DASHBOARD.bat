@echo off
echo Demarrage du dashboard... patientez quelques secondes.
cd /d "%~dp0"
"C:\Users\Ode LOUKEBADIO\AppData\Local\Programs\R\R-4.6.1\bin\Rscript.exe" -e "shiny::runApp('shiny_app', launch.browser=TRUE)"
pause
