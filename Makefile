all:
	ghc -package MissingH -package containers bckw_interpreter.hs -o bckw_interpreter.exe
	time ./bckw_interpreter.exe

clean:
	rm *.hi *.o *.exe *.bckwgpe *.bckw *.out
