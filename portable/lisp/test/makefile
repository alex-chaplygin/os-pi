#TARGET=X32
TARGET=X64
SHELL=bash
ifeq ($(TARGET), X64)
	CFLAGS=-O3 -I. -I../ -I../../../include -g -Wno-incompatible-pointer-types -Wno-pointer-to-int-cast -Wno-int-to-pointer-cast -Wno-int-conversion -fno-omit-frame-pointer #--coverage
	ASMFLAGS=-f elf64 -g -dTARGET_x86_64
else
	CFLAGS=-O3 -DX32 -I. -I../ -I../../../include -g -Wno-incompatible-pointer-types -Wno-pointer-to-int-cast -Wno-int-to-pointer-cast -Wno-int-conversion -fno-omit-frame-pointer #--coverage
	ASMFLAGS=-f elf32 -g -dTARGET_x86
endif
LDFLAGS=-lgcov -lm
TESTS=/tmp/test_lexer /tmp/test_symbols /tmp/test_objects /tmp/test_parser /tmp/test_eval_int /tmp/test_arrays /tmp/test_arith /tmp/test_str_int /tmp/test_pair /tmp/test_mpa /tmp/test_threads
PROFILE=/tmp/baselisp.lsp

all: $(TESTS)

/tmp/test_lexer: test_lexer.c ../lexer.c
	gcc $(CFLAGS) $(LDFLAGS) -o $@ $^
/tmp/test_eval_int: test_eval_int.c ../eval.c ../symbols.c ../objects.c ../pair.c ../alloc.c ../bind.c
	gcc $(CFLAGS) $(LDFLAGS) -o $@ $^
/tmp/test_pair: test_pair.c ../symbols.c ../objects.c ../pair.c ../alloc.c ../eval.c ../bind.c
	gcc $(CFLAGS) $(LDFLAGS) -o $@ $^
/tmp/test_arith: test_arith.c ../eval.c ../symbols.c ../objects.c ../arith.c ../alloc.c ../bind.c
	gcc $^ $(CFLAGS) $(LDFLAGS) -o $@
/tmp/test_symbols: test_symbols.c ../symbols.c
	gcc $(CFLAGS) $(LDFLAGS) -o $@ $^
/tmp/test_objects: test_objects.c ../objects.c ../alloc.c ../bind.c
	gcc $(CFLAGS) $(LDFLAGS) -o $@ $^
/tmp/test_parser: test_parser.c ../parser.c ../objects.c ../alloc.c ../symbols.c ../bind.c
	gcc $(CFLAGS) $(LDFLAGS) -o $@ $^
/tmp/test_arrays: test_arrays.c ../symbols.c ../objects.c ../array.c ../alloc.c ../bind.c
	gcc $(CFLAGS) $(LDFLAGS) -o $@ $^
/tmp/test_str_int: test_str_int.c ../symbols.c ../objects.c ../str.c ../alloc.c ../bind.c
	gcc $(CFLAGS) $(LDFLAGS) -o $@ $^
/tmp/switch.o: ../../../x86/switch.asm
	nasm $(ASMFLAGS) -o $@ $^
/tmp/test_threads: test_threads.c ../eval.c ../symbols.c ../objects.c ../threads.c ../alloc.c ../bind.c /tmp/switch.o
	gcc $(CFLAGS) $(LDFLAGS) -o $@ $^
/tmp/test_sys: test_sys.c ../eval.c ../symbols.c ../objects.c ../parser.c ../lexer.c ../arith.c ../str.c ../array.c ../pair.c ../predicates.c ../alloc.c ../error.c ../bind.c ../threads.c /tmp/switch.o
	gcc $^ $(CFLAGS) -D REPL $(LDFLAGS) -o $@
/tmp/test_comp_d: test_comp.c ../eval.c ../objects.c ../parser.c ../lexer.c ../arith.c ../str.c ../array.c ../pair.c ../predicates.c ../alloc.c ../error.c ../vm.c ../bind.c ../predicates.c ../symbols.c ../threads.c /tmp/switch.o
	gcc $^ $(CFLAGS) -D REPL -D DEBUG -D VM $(LDFLAGS) -o $@
/tmp/test_comp: test_comp.c ../eval.c ../objects.c ../parser.c ../lexer.c ../arith.c ../str.c ../array.c ../pair.c ../predicates.c ../alloc.c ../error.c ../vm.c ../bind.c ../predicates.c ../symbols.c ../threads.c /tmp/switch.o
	gcc $^ $(CFLAGS) -D REPL -D VM $(LDFLAGS) -o $@
/tmp/prog: test_comp.c ../eval.c ../objects.c ../parser.c ../lexer.c ../arith.c ../str.c ../array.c ../pair.c ../predicates.c ../alloc.c ../error.c ../vm.c ../bind.c ../predicates.c ../symbols.c ../threads.c /tmp/switch.o /tmp/code.o
	gcc $^ $(CFLAGS) -D MACHINE $(LDFLAGS) -o $@ -no-pie
/tmp/test_comp_debug: test_comp.c ../eval.c ../objects.c ../parser.c ../lexer.c ../arith.c ../str.c ../array.c ../pair.c ../predicates.c ../alloc.c ../error.c ../vm.c ../bind.c ../predicates.c ../symbols.c ../threads.c /tmp/switch.o
	gcc $^ $(CFLAGS) -O0 -D REPL -D VM -D DEBUG -D BIGDEBUG $(LDFLAGS) -o $@
/tmp/lisp: test_sys.c ../eval.c ../symbols.c ../objects.c ../parser.c ../lexer.c ../arith.c ../str.c ../array.c ../pair.c ../predicates.c ../alloc.c ../error.c ../bind.c ../threads.c /tmp/switch.o
	gcc $^ $(CFLAGS) -D DEBUG $(LDFLAGS) -o $@
/tmp/repl_lisp: test_sys.c ../eval.c ../symbols.c ../objects.c ../parser.c ../lexer.c ../arith.c ../str.c ../array.c ../pair.c ../predicates.c ../alloc.c ../error.c ../bind.c ../threads.c /tmp/switch.o
	gcc $^ $(CFLAGS) -DREPL -DDEBUG $(LDFLAGS) -o $@
/tmp/test_mpa: test_mpa.c ../mpa.c
	gcc $^ $(CFLAGS) $(LDFLAGS) -o $@
/tmp/test_libc: ../mpa.c ../../float.c test_libc.c
	gcc $^ $(CFLAGS) $(LDFLAGS) -o $@
/tmp/test_vm: ../vm.c test_vm.c
	gcc $^ $(CFLAGS) $(LDFLAGS) -o $@

test: $(TESTS) /tmp/test_sys
	for test in $(TESTS); do bash -c $$test ; done
	sh pair.sh
	sh sys_all

coverage: $(TESTS) /tmp/test_sys
	lcov -c -i -d ../ -o /tmp/base.info
	for test in $(TESTS); do rm $$test; make $$test; bash -c $$test ; lcov -c -d ../ -o $$test.info ;	done
	./make_report

profile: /tmp/switch.o
	gcc test_sys.c ../eval.c ../symbols.c ../objects.c ../parser.c ../lexer.c ../arith.c ../str.c ../array.c ../pair.c ../predicates.c ../alloc.c ../error.c ../bind.c ../threads.c /tmp/switch.o $(CFLAGS) $(LDFLAGS) -g -pg -o /tmp/profile
	make -C .. $(PROFILE)
	for i in `seq 1 1`; do /tmp/profile <$(PROFILE)  ; mv gmon.out gmon.out.$$i ; done
	gprof -s /tmp/profile gmon.out.*
	gprof /tmp/profile gmon.sum >/tmp/report
