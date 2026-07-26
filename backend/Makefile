all:
	ghc -package MissingH -package containers -package array bckw_interpreter.hs -O3 -o interpreter.exe
	time ./interpreter.exe

clean:
	rm *.hi *.o *.exe *.bckwgpe *.bckw *.out
