
x_dimensionality_flag=$1 #1 if x is coordinate is not zero and 0 if it is
y_dimensionality_flag=$2 #1 if y is coordinate is not zero and 0 if it is
z_dimensionality_flag=$3 #1 if z is coordinate is not zero and 0 if it is

xd=$x_dimensionality_flag
yd=$y_dimensionality_flag
zd=$z_dimensionality_flag

if [[ $xd -eq 0 ]]
then
	cp differentiators/dfbydx_null.f dfbydx.f
	cp differentiators/d2fdx2_null.f d2fdx2.f
	
	echo "Copying NULL differentiators for x"
elif [[ $xd -eq 1 ]]
then 
	cp differentiators/dfbydx.f dfbydx.f
	cp differentiators/d2fdx2.f d2fdx2.f

	echo "Copying NORMAL differentiators for x"
else
	echo "Wrong input for x dimensionality!"
	exit
fi

if [[ $yd -eq 0 ]]
then
	cp differentiators/dfbydy_null.f dfbydy.f
	cp differentiators/d2fdy2_null.f d2fdy2.f

	echo "Copying NULL differentiators for y"
elif [[ $yd -eq 1 ]]
then 
	cp differentiators/dfbydy.f dfbydy.f
	cp differentiators/d2fdy2.f d2fdy2.f

	echo "Copying NORMAL differentiators for y"
else
	echo "Wrong input for y dimensionality!"
	exit
fi

if [[ $zd -eq 0 ]]
then
	cp differentiators/dfbydz_null.f dfbydz.f
	cp differentiators/d2fdz2_null.f d2fdz2.f

	echo "Copying NULL differentiators for z"
elif [[ $zd -eq 1 ]]
then 
	cp differentiators/dfbydz.f dfbydz.f
	cp differentiators/d2fdz2.f d2fdz2.f

	echo "Copying NORMAL differentiators for z"
else
	echo "Wrong input for z dimensionality!"
	exit
fi


if [[ $xd -eq 0 ]] || [[ $yd -eq 0 ]]
then
	cp differentiators/d2fdxy_null.f d2fdxy.f

	echo "Copying NULL differentiators for xy"
else
	cp differentiators/d2fdxy.f d2fdxy.f

	echo "Copying NORMAL differentiators for xy"
fi

if [[ $xd -eq 0 ]] || [[ $zd -eq 0 ]]
then
	cp differentiators/d2fdxz_null.f d2fdxz.f

	echo "Copying NULL differentiators for xz"
else
	cp differentiators/d2fdxz.f d2fdxz.f

	echo "Copying NORMAL differentiators for xz"
fi

if [[ $yd -eq 0 ]] || [[ $zd -eq 0 ]]
then
	cp differentiators/d2fdyz_null.f d2fdyz.f

	echo "Copying NULL differentiators for yz"
else
	cp differentiators/d2fdyz.f d2fdyz.f

	echo "Copying NORMAL differentiators for yz"
fi

