FC:=gfortran
INC:=`pkg-config --cflags stdlib`
LIB:=`pkg-config --libs stdlib`

programs:=main

all: ${programs}

${programs}: %: %.f90
	${FC} ${INC} $< ${LIB} -o $@

.PHONY: all
