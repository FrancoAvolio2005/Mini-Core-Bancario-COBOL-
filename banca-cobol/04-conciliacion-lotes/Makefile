COBC = cobc
SRC  = src/lote.cob
BIN  = bin/lote

all: $(BIN)

$(BIN): $(SRC)
	mkdir -p bin
	$(COBC) -x -fixed -o $(BIN) $(SRC)

run: all
	./$(BIN)

clean:
	rm -rf bin maestro.dat lote.dat maestro-actualizado.dat reporte-lote.txt rechazos.txt
