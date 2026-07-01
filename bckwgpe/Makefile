input_map:
	g++ input_map.cpp -o input_map.exe
	./input_map.exe < input_map.txt > coco_compiler.bckwgpe

compile:
	g++ input_map.cpp -o input_map.exe
	./input_map.exe < input_map.txt > coco_compiler.bckwgpe
	ghc bckwgpe_interpreter.hs -O3 -o bckwgpe_interpreter.exe
	time ./bckwgpe_interpreter.exe "coco_compiler.bckwgpe" "main.cocotxt" "reduced.bckwgpe" "compiled.bckwgpe"
	time ./bckwgpe_interpreter.exe "compiled.bckwgpe" "main.in" "reduced2.bckwgpe" "main.out"

run:
	ghc bckwgpe_interpreter.hs -O3 -o bckwgpe_interpreter.exe
	time ./bckwgpe_interpreter.exe "main.bckwgpe" "main.in" "reduced.bckwgpe" "main.out"

test:
	ghc bckwgpe_interpreter.hs -O3 -o bckwgpe_interpreter.exe
	time ./bckwgpe_interpreter.exe "coco_compiler.bckwgpe" "main.cocotxt" "reduced.bckwgpe" "main.out"

clean:
	rm *.hi *.o *.exe *.bckwgpe *.bckw *.out

all: compile