all:
	ghc -package MissingH -package containers -package array TypeCheck.hs -o TypeCheck.exe
	time ./TypeCheck.exe

clean:
	rm *.hi *.o *.exe *.bckwgpe *.bckw *.out
