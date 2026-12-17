all : run

F90 = gfortran

FFLAGS = -g -Wall -Wextra -fcheck=all -fbacktrace #Commandes de débugage

run : donnees.o type.o systeme.o solveur.o main.o
	$(F90) $(FFLAGS) -o run donnees.o type.o systeme.o solveur.o main.o

donnees.o : donnees.f90
	$(F90) $(FFLAGS) -c donnees.f90

type.o : type.f90 donnees.o
	$(F90) $(FFLAGS) -c type.f90

systeme.o : systeme.f90 donnees.o type.o
	$(F90) $(FFLAGS) -c systeme.f90

solveur.o : solveur.f90 donnees.o
	$(F90) $(FFLAGS) -c solveur.f90

main.o : main.f90 donnees.o type.o systeme.o solveur.o
	$(F90) $(FFLAGS) -c main.f90

clean :
	rm -f *.o *.mod run
