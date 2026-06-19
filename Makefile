input_map:
	g++ input_map.cpp -o input_map.exe
	./input_map.exe < input_map.txt > coco_compiler.bckw

run:
	ghc bckw_interpreter.hs -O3
	time ./bckw_interpreter

clean:
	rm *.hi *.o *.exe bckw_interpreter main.out reduced.bckw