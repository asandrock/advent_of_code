FC:=gfortran
FFLAGS:=-Wall
INC:=`pkg-config --cflags stdlib`
LIB:=`pkg-config --libs stdlib`

PROGS:=main main2

all: ${PROGS}

${PROGS}: %: %.f90
	${FC} ${FFLAGS} ${INC} $^ ${LIB} -o $@
