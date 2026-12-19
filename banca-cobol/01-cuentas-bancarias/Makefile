COBC = cobc
SRC  = src/cuentas.cob
BIN  = bin/cuentas

all: $(BIN)

$(BIN): $(SRC)
	mkdir -p bin
	$(COBC) -x -fixed -o $(BIN) $(SRC)

run: all
	./$(BIN)

clean:
	rm -rf bin cuentas.dat movimientos.dat
