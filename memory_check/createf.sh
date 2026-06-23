#!/bin/bash

echo "       PROGRAM MEM_CHECK" > memcheck.f
echo "                        " >> memcheck.f
echo "       INCLUDE 'com_senga2.h'" >> memcheck.f
echo "       INCLUDE 'com_em.h'" >> memcheck.f
echo "                        " >> memcheck.f
echo "       INTEGER BYTECOUNTER" >> memcheck.f
echo "                        " >> memcheck.f
echo "                        " >> memcheck.f
echo "       BYTECOUNTER = 0  " >> memcheck.f
echo "                        " >> memcheck.f
echo "                        " >> memcheck.f



firstline=$(grep -n "COMMON/EMF/" ../com_em.h | cut -f1 -d:)
lastline=$(awk  "(NR>$firstline && ! NF) { print NR; exit }" ../com_em.h)

sed -n "${firstline},${lastline}p" ../com_em.h > temp_file

sed -i 's/+//g' temp_file
sed -i -e 's|COMMON/EMF/||g' temp_file
sed "s/^[ \t]*//" -i temp_file
tr , '\n' < temp_file > temp_file_2
mv temp_file_2 temp_file
sed -i -e '/^[[:space:]]*$/d' temp_file
sed -i -e 's/$/)/' temp_file 
sed -i -e 's/^/       BYTECOUNTER = BYTECOUNTER + SIZEOF(/' temp_file
cat temp_file >> memcheck.f
rm temp_file

echo "                        " >> memcheck.f
echo "                        " >> memcheck.f
echo "       WRITE(*,*) '    TOTAL BYTES = ', BYTECOUNTER " >> memcheck.f
echo "                        " >> memcheck.f
echo "       BYTECOUNTER = BYTECOUNTER/1024" >> memcheck.f
echo "       WRITE(*,*) '' " >> memcheck.f
echo "       WRITE(*,*) 'TOTAL KILOBYTES = ', BYTECOUNTER " >> memcheck.f
echo "                        " >> memcheck.f
echo "       BYTECOUNTER = BYTECOUNTER/1024" >> memcheck.f
echo "       WRITE(*,*) '' " >> memcheck.f
echo "       WRITE(*,*) 'TOTAL MEGABYTES = ', BYTECOUNTER " >> memcheck.f
echo "                        " >> memcheck.f
echo "       BYTECOUNTER = BYTECOUNTER/1024" >> memcheck.f
echo "       WRITE(*,*) '' " >> memcheck.f
echo "       WRITE(*,*) 'TOTAL GIGABYTES = ', BYTECOUNTER " >> memcheck.f

echo "       END" >> memcheck.f
       
make

