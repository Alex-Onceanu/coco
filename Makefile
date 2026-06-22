input_map:
	g++ input_map.cpp -o input_map.exe
	./input_map.exe < input_map.txt > coco_compiler.bckw

compile:
	g++ input_map.cpp -o input_map.exe
	./input_map.exe < input_map.txt > coco_compiler.bckw
	ghc bckw_interpreter.hs -O3 -o bckw_interpreter.exe
	time ./bckw_interpreter.exe "coco_compiler.bckw"
	cp main.out compiled.bckw
	time ./bckw_interpreter.exe "compiled.bckw"

run:
	ghc bckw_interpreter.hs -O3 -o bckw_interpreter.exe
	time ./bckw_interpreter.exe "coco_compiler.bckw"

clean:
	rm *.hi *.o *.exe *.bckw *.out