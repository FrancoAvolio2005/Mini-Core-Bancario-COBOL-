COBC = cobc
SRC  = src/cajero.cob
BIN  = bin/cajero

all: $(BIN)

$(BIN): $(SRC)
	mkdir -p bin
	$(COBC) -x -fixed -o $(BIN) $(SRC)

run: all
	./$(BIN)

clean:
	rm -rf bin cajero.dat
