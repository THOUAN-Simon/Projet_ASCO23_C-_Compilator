OCAMLC = ocamlc
OCAMLOPT = ocamlopt
OCAMLYACC = ocamlyacc
OCAMLLEX = ocamllex
OCAMLFIND = ocamlfind
OCAMLFLAGS = -w -26


SOURCES = ast.ml lexer.mll parser.mly checker.ml printer.ml dot.ml main.ml
GENERATED = lexer.ml parser.ml parser.mli
OBJECTS = ast.cmo lexer.cmo parser.cmo checker.cmo printer.cmo dot.cmo main.cmo

TARGET = cmoins

all: $(TARGET)

$(TARGET): $(OBJECTS)
	$(OCAMLC) $(OCAMLFLAGS) -o $@ $^

%.cmo: %.ml
	$(OCAMLC) $(OCAMLFLAGS) -c $<

# génération du parser
parser.ml parser.mli: parser.mly
	$(OCAMLYACC) $<

# génération du lexer
lexer.ml: lexer.mll parser.mli
	$(OCAMLLEX) $<



lexer.cmo: parser.cmi lexer.ml
	$(OCAMLC) $(OCAMLFLAGS) -c lexer.ml

parser.cmo: parser.ml
	$(OCAMLC) $(OCAMLFLAGS) -c parser.ml

parser.cmi: parser.mli
	$(OCAMLC) $(OCAMLFLAGS) -c parser.mli

checker.cmo: checker.ml ast.cmo
	$(OCAMLC) $(OCAMLFLAGS) -c checker.ml

printer.cmo: printer.ml ast.cmo
	$(OCAMLC) $(OCAMLFLAGS) -c printer.ml

dotgen.cmo: dotgen.ml ast.cmo printer.cmo
	$(OCAMLC) $(OCAMLFLAGS) -c dotgen.ml

main.cmo: main.ml ast.cmo parser.cmi lexer.cmo checker.cmo printer.cmo dot.cmo
	$(OCAMLC) $(OCAMLFLAGS) -c main.ml

ast.cmo: ast.ml
	$(OCAMLC) $(OCAMLFLAGS) -c ast.ml

clean:
	rm -f $(GENERATED) *.cmo *.cmi *.o $(TARGET)
	rm -f parser.ml parser.mli lexer.ml

.PHONY: all clean