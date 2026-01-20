OCAMLC=ocamlc
OCAMLLEX=ocamllex
OCAMLYACC=ocamlyacc
HEADERS=headers
SRC=src
OBJ=obj
BIN=bin
INCLUDES=-I $(OBJ)

all: usage 

usage: 
	@echo "Type \"make lexpar\" first.\nThen \"make main\" or \"make printAST\"." 

lexpar: lexer parser

lexer: $(SRC)/lexer.mll
	$(OCAMLLEX) $<

parser: $(SRC)/parser.mly 
	$(OCAMLYACC) $<
	mv $(SRC)/parser.mli $(HEADERS)/parser.mli

$(OBJ)/%.cmi: $(HEADERS)/%.mli
	$(OCAMLC) $(INCLUDES) -c $< -o $@

$(OBJ)/%.cmo: $(SRC)/%.ml
	$(OCAMLC) $(INCLUDES) -c $< -o $@

main: $(OBJ)/ast.cmo $(OBJ)/parser.cmo $(OBJ)/lexer.cmo $(OBJ)/checkScope.cmo $(OBJ)/checkTypes.cmo $(OBJ)/main.cmo
	$(OCAMLC) $(INCLUDES) -o $(BIN)/$@ $^

printAST: $(OBJ)/ast.cmo $(OBJ)/parser.cmo $(OBJ)/lexer.cmo $(OBJ)/printAST.cmo
	$(OCAMLC) $(INCLUDES) -o $(BIN)/$@ $^

clean:
	rm -f $(OBJ)/*
	rm -f $(BIN)/*
	rm $(SRC)/lexer.ml
	rm $(SRC)/parser.ml
	rm $(HEADERS)/parser.mli

include .depend
