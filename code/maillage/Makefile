F90 = gfortran
FFLAGS = -Wall -Wextra -g -fcheck=all -ffree-line-length-none -ffpe-trap=invalid,zero,overflow -fbounds-check
EXE = exec

all : $(EXE)

$(EXE) : main.o donnees_mod.o precision_mod.o function_mod.o init_mod.o walk_mod.o cavity_mod.o delaunay_ball_mod.o post_treatment_mod.o
	$(F90) $(FFLAGS) -o $(EXE) $^

precision_mod.o : precision_mod.f90
	$(F90) $(FFLAGS) -c $<

donnees_mod.o : donnees_mod.f90 precision_mod.o
	$(F90) $(FFLAGS) -c $<

function_mod.o : function_mod.f90 donnees_mod.o precision_mod.o
	$(F90) $(FFLAGS) -c $<

init_mod.o : init_mod.f90 donnees_mod.o precision_mod.o function_mod.o
	$(F90) $(FFLAGS) -c $<

walk_mod.o : walk_mod.f90 donnees_mod.o precision_mod.o function_mod.o
	$(F90) $(FFLAGS) -c $<

cavity_mod.o : cavity_mod.f90 donnees_mod.o precision_mod.o function_mod.o
	$(F90) $(FFLAGS) -c $<

delaunay_ball_mod.o : delaunay_ball_mod.f90 donnees_mod.o precision_mod.o function_mod.o
	$(F90) $(FFLAGS) -c $<

post_treatment_mod.o : post_treatment_mod.f90 donnees_mod.o precision_mod.o
	$(F90) $(FFLAGS) -c $<

main.o : main.f90 donnees_mod.o precision_mod.o init_mod.o walk_mod.o cavity_mod.o delaunay_ball_mod.o post_treatment_mod.o
	$(F90) $(FFLAGS) -c $<

clean : 
	rm -f *.o *.mod $(EXE)
