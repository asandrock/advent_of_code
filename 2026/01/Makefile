FC:=gfortran
INC:=`pkg-config --cflags stdlib`
LIB:=`pkg-config --libs stdlib`

programs:=main main2

all: ${programs}

${programs}: %: %.f90
	${FC} ${INC} $< ${LIB} -o $@

.PHONY: all
