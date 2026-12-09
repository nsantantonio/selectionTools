pkg=selectionTools
cd ../
R CMD build $pkg
R CMD INSTALL $pkg
cd $pkg
