input_map:
	g++ input_map.cpp -o input_map.exe
	./input_map.exe < input_map.txt > coco_compiler.bckw

compile:
	g++ input_map.cpp -o input_map.exe
	./input_map.exe < input_map.txt > coco_compiler.bckw
	ghc bckw_interpreter.hs -O3 -o bckw_interpreter.exe
	time ./bckw_interpreter.exe "coco_compiler.bckw" "main.cocotxt" "reduced.bckw" "compiled.bckw"
	time ./bckw_interpreter.exe "compiled.bckw" "main.in" "reduced2.bckw" "main.out"

run:
	ghc bckw_interpreter.hs -O3 -o bckw_interpreter.exe
	time ./bckw_interpreter.exe "main.bckw" "main.in" "reduced.bckw" "main.out"

test:
	ghc bckw_interpreter.hs -O3 -o bckw_interpreter.exe
	time ./bckw_interpreter.exe "coco_compiler.bckw" "main.cocotxt" "reduced.bckw" "main.out"


clean:
	rm *.hi *.o *.exe *.bckw *.out