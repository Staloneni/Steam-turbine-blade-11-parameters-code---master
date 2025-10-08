# plot.plt
set title "Wygenerowany stopien turbinowy dla pentanu"
set key top right
set grid
set xlabel "x" font "Times-Roman,8"
set ylabel "y" font "Times-Roman,8"
m="Model stopnia kierowniczego dla ethane duze.txt"
n="Model stopnia wirnikowego dla ethane duze.txt"
plot [0:150] [0:75] m with points title "Stopien kierowniczy" lc rgb "red", n with points title "Stopien wirnikowy" lc rgb "blue"