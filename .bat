@echo off 

for /f "tokens=*" %%i in ('opam env --switch=default') do @%%i

echo synced opam env