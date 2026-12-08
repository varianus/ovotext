FPC = fpc
FPCFLAGS = -O2 -Mobjfpc -Sh -vewnhi
SOURCES = textscript.pas uBuffer.pas uAST.pas uLexer.pas uParser.pas uInterpreter.pas

ifeq ($(OS),Windows_NT)
TARGET = textscript.exe
RUN_PREFIX =
else
TARGET = textscript
RUN_PREFIX = ./
endif

.PHONY: all clean test

all: $(TARGET)

$(TARGET): $(SOURCES)
	$(FPC) $(FPCFLAGS) textscript.pas

test: $(TARGET)
	$(RUN_PREFIX)$(TARGET) examples/normalize_log.tsl examples/sample_log.txt
	$(RUN_PREFIX)$(TARGET) examples/add_line_numbers.tsl examples/sample_code.txt
	$(RUN_PREFIX)$(TARGET) examples/csv_to_markdown.tsl examples/sample_data.csv

clean:
ifeq ($(findstring cmd,$(SHELL)),cmd)
	-del /Q textscript.exe *.o *.ppu 2>nul
else
	rm -f textscript textscript.exe *.o *.ppu
endif
