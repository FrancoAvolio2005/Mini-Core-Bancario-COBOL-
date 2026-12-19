COBC = cobc
SRC  = src/cartera.cob
BIN  = bin/cartera

all: $(BIN)

$(BIN): $(SRC)
	mkdir -p bin
	$(COBC) -x -fixed -o $(BIN) $(SRC)

run: all
	./$(BIN)

clean:
	rm -rf bin creditos.dat reporte-cartera.txt
