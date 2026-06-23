
sed -i '73s/.*/        PBLCI = 75/' emfout.f
sed -i '74s/.*/        PBLCJ = 25/' emfout.f
sed -i '75s/.*/        PBLCK = 25/' emfout.f
make 
./Senga2 1
mv empb.res empb_i_j_k.res

sed -i '73s/.*/        PBLCI = 75+1/' emfout.f
sed -i '74s/.*/        PBLCJ = 25/' emfout.f
sed -i '75s/.*/        PBLCK = 25/' emfout.f
make 
./Senga2 1
mv empb.res empb_ip1_j_k.res

sed -i '73s/.*/        PBLCI = 75/' emfout.f
sed -i '74s/.*/        PBLCJ = 25+1/' emfout.f
sed -i '75s/.*/        PBLCK = 25/' emfout.f
make 
./Senga2 1
mv empb.res empb_i_jp1_k.res

sed -i '73s/.*/        PBLCI = 75/' emfout.f
sed -i '74s/.*/        PBLCJ = 25/' emfout.f
sed -i '75s/.*/        PBLCK = 25+1/' emfout.f
make 
./Senga2 1
mv empb.res empb_i_j_kp1.res

sed -i '73s/.*/        PBLCI = 75+1/' emfout.f
sed -i '74s/.*/        PBLCJ = 25+1/' emfout.f
sed -i '75s/.*/        PBLCK = 25/' emfout.f
make 
./Senga2 1
mv empb.res empb_ip1_jp1_k.res

sed -i '73s/.*/        PBLCI = 75+1/' emfout.f
sed -i '74s/.*/        PBLCJ = 25/' emfout.f
sed -i '75s/.*/        PBLCK = 25+1/' emfout.f
make 
./Senga2 1
mv empb.res empb_ip1_j_kp1.res

sed -i '73s/.*/        PBLCI = 75/' emfout.f
sed -i '74s/.*/        PBLCJ = 25+1/' emfout.f
sed -i '75s/.*/        PBLCK = 25+1/' emfout.f
make 
./Senga2 1
mv empb.res empb_i_jp1_kp1.res

sed -i '73s/.*/        PBLCI = 75+1/' emfout.f
sed -i '74s/.*/        PBLCJ = 25+1/' emfout.f
sed -i '75s/.*/        PBLCK = 25+1/' emfout.f
make 
./Senga2 1
mv empb.res empb_ip1_jp1_kp1.res
