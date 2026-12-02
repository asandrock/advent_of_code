FC:=gfortran
INC:=`pkg-config --cflags stdlib`
LIB:=`pkg-config --libs stdlib`
FFLAGS:=-Wall

programs:=main main2

all: ${programs}

${programs}: %: %.f90
	${FC} ${FFLAGS} ${INC} $^ ${LIB} -o $@
