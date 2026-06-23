#set multiplot layout 3,4

do for [spec in "\
temp \
uvel \
dens \
pres \
ener \
elfx \
potf \
qden \
yf22 \
yf23 \
yf24 \
yf25 \
"] {
	set title spec
	set key right bottom 
	plot for [i=0:4] "<head -601 ".spec."00000".i.".res | tail -201" u 1:2 w l title "proc ".i."" linewidth 3, for [i=0:4] "<tail -201  ".spec."00000".i.".res" u 1:2 w l title "proc ".i."" linewidth 3 
	pause -1
}
#pause -1

#yf01 
#yf02 
#yf03 
#yf04 
#yf05 
#yf06 
#yf07 
#yf08 
#yf09 
#yf10 
#yf11 
#yf12 
#yf13 
#yf14 
#yf15 
#yf16 
#yf17 
#yf18 
#yf19 
#yf20 
#yf21 
#yf26 

