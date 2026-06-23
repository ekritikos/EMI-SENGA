
arrh="com_senga2.h"
declare -a arrf=("elmagf.f" "bcelma.f" "extels.f" "extmas.f" "fdtdem.f" "emfint.f" "mparem.f" "lrntzf.f")

if [[ $1 == "EM" ]];
then

	for j in $(seq 0 40)
	do
	
		echo "______________________________________________________________"
	
	done
	
	for j in $(seq 0 5)
	do

		echo "  "

	done

	for i in "${arrf[@]}"
	do
		echo "_____________________________ $i _____________________________"
			   
		pattern=".f"
		new_pattern=".o"
		rm -f ${i//$pattern/$new_pattern}
			   
####		mpif77 $(com_senga2.h com_espect.h) -c $i
		mpif77 -c $i
	   
	done

else

	make clean
	make

fi

