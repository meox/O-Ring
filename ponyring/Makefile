all:
	docker run -v `pwd`:/src/main ponylang/ponyc:release
	mv main ring

clean:
	rm -f ring

.PHONY: all

