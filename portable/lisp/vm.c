#include <string.h>
#include <stdlib.h>
#include <stdio.h>
#include "objects.h"
#include "alloc.h"
#include "vm.h"
#include "symbols.h"
#include "arith.h"
#include "str.h"
#include "eval.h"
#include "pair.h"
#include "str.h"
#include "array.h"
#include "predicates.h"
#include "bind.h"
#include "arith.h"
#ifdef VM
#include "threads.h"
#endif
#ifdef OS
#include "../../include/x86/sys.h"
#endif

#define FUNCALL 8 // номер примитива funcall
#define APPLY 37 // номер примитива apply
#define REG_CALL 12 // операция return
#define RETURN_OP 13 // операция return
#define MAX_ARGS 16 // максимальное число аргументов в функции-замыкании

//Размер памяти программы
int program_size;
//Количество констант, переданных виртуальной машине
int const_count;
//Количество глобальных переменных, переданных виртуальной машине
int global_var_count;

//Память программы, в которой хранятся инструкции в виде типа NUMBER
int *program_memory;
//Указатель, ссылающийся на память, в которой хранятся константы
object_t *const_memory;
//Указатель, ссылающийся на память, в которой хранятся глобальные переменные
object_t *global_var_memory;
#ifdef MACHINE
//Стек, хранящий объекты любых типов
object_t stack[STACK_SIZE];
// Стек для catch (используется напрямую из x86-64/code.asm)
vm_catch_t catch_stack[STACK_SIZE];
#else
// Стеки по умолчанию для главного потока VM (до создания потоков или без них)
static object_t default_vm_stack[STACK_SIZE];
static vm_catch_t default_vm_catch_stack[STACK_SIZE];
// Указатель на базу стека текущего потока VM
object_t *stack = default_vm_stack;
// Указатель на базу стека catch текущего потока VM
vm_catch_t *catch_stack = default_vm_catch_stack;
#endif
// Размер текущего стека VM в элементах
int vm_stack_size = STACK_SIZE;
//Указатель на вершину стека
object_t *stack_top;
// Указатель стека catch
vm_catch_t *catch_top;
//Хранит указатель на текущую выполняемую инструкцию
int *pc_reg;
//Хранит результат последней операции
object_t acc_reg;
//Хранит текущий кадр активации
object_t frame_reg;
//Регистр замыкания - объекта-функции
object_t func_reg;
//хранит флаг работы машины
int working = 1;

// Таблица примитивов
// Должна соответствовать таблице компилятора boot/compiler/common.lsp
struct prim {
    void* func; 
    int args_count;
} nprims[] = {
    { add, 0 },
    { sub, 1 },
    { mul, 0 },
    { DIV, 1 },
    { bitwise_and, 0 },
    { bitwise_or, 0 },
    { bitwise_xor, 0 },
    { concat, 0 },
    { funcall, 1 },
    { print_object, 0 },
    { error_func, 0 }
}, prims[] = {
    car , 1, cdr , 1, atom , 1, new_pair , 2, rplaca , 2, rplacd , 2,
    mod , 2, shift_left , 2, shift_right , 2, eq , 2, equal , 2, gt , 2, less , 2,
    SIN , 1, COS , 1, SQRT , 1,
    intern , 1, symbol_name , 1, symbol_function , 1, string_size , 1, int_to_str , 1, code_char , 1, char_code , 1, PUTCHAR , 1, str_char , 2, subseq , 3,
    make_array , 1, make_string , 2, array_size , 1, aref , 2, seta , 3, sets , 3,
    symbolp , 1, integerp , 1, pairp , 1,
    functionp , 1, gensym , 0, apply , 2,
    ROUND, 1, bitwise_not, 1,
    add2, 2, sub2, 2, mul2, 2, DIV2, 2, bitwise_and2, 2, bitwise_or2, 2, bitwise_xor2, 2,
    arrayp, 1, stringp, 1, lisp_eval, 1, floatp, 1, charp, 1,
    alloc_bytes, 1, array_addr, 1,
#ifdef VM
    thread_spawn, 1, thread_yield, 0, thread_kill, 1,
    current_thread_id, 0, thread_state, 1,
    sem_create, 1, sem_wait, 1, sem_signal, 1,
#endif
#ifdef OS
    INB, 1,
    INW, 1,
    INDW, 1,
    INSW, 2,
    OUTB, 2,
    OUTW, 2,
    OUTDW, 2,
    OUTSW, 2,
    SET_CURSOR, 2,
    SET_COLOR, 1,
    SET_BACK_COLOR, 1,
    HIDE_CURSOR, 0,
    SHOW_CURSOR, 0,
    SET_INT_HANDLER, 2,
    send_text_buffer, 5,
    send_graphics_buffer, 5,
    MEMCPY, 3,
    halt_return, 0,
    mem_set_int, 2,
    get_symbol_table, 0,
#endif
};

void (*instructions[])() =
    {
	const_inst,
	jmp_inst,
	jnt_inst,
	alloc_inst,
	global_ref_inst,
	global_set_inst,
	local_ref_inst,
	local_set_inst,
	deep_ref_inst,
	deep_set_inst,
	push_inst,
	pack_inst,
	reg_call_inst,
	return_inst,
	fix_closure_inst,
	save_frame_inst,
	set_frame_inst,
	restore_frame_inst,
	prim_inst,
	nprim_inst,
	halt,
	prim_closure,
	nprim_closure,
	catch_inst,
	throw_inst,
	pop_inst,
	func_call_inst,
	check_prim_inst,
	prim_call_inst,
    };

/** 
 * @brief Инициализирует виртуальную машину 
 *
 * @param *prog_mem - память программы
 * @param prog_size - размер памяти программы
 * @param *const_mem - память программы, в которой хранятся константы 
 * @param const_c - количество констант, переданных виртуальной машине
 * @param glob_var_c - количество глобальных переменных, переданных виртуальной машине
 */
void vm_init(int *prog_mem, int prog_size, object_t *const_mem, int const_c, int glob_var_c)
{
    program_size = prog_size;
    program_memory = prog_mem;
    const_count = const_c;
    const_memory = const_mem;
    global_var_count = glob_var_c;
    global_var_memory = alloc_region(global_var_count * sizeof(object_t));
    global_var_memory[0] = t;
    global_var_memory[1] = const_memory[1] = NULLOBJ;
#ifndef MACHINE
    stack = default_vm_stack;
    catch_stack = default_vm_catch_stack;
#endif
    vm_stack_size = STACK_SIZE;
    pc_reg = program_memory;
    acc_reg = NULLOBJ;
    stack_top = stack + vm_stack_size - 1;
    catch_top = catch_stack + vm_stack_size - 1;
    frame_reg = NULLOBJ;
    func_reg = NULLOBJ;
    working = 1;
}

/**
 * @brief Извлекает очередной код из программы и передвигает указатель
 */
static inline int fetch()
{
    return *pc_reg++;
}

/**
 * @brief Функция, помещающая константу с номером num в регистр ACC
 */
void const_inst()
{
    int n = fetch();
    acc_reg = const_memory[n];
#ifdef VMDEBUG    
    printf("CONST %d ", n);
    PRINT(acc_reg);
#endif    
}

/**
 * @brief Функция безусловного перехода на ofs относительно PC
 */
void jmp_inst()
{
    int ofs = fetch(); 
    pc_reg += ofs - 2;
#ifdef VMDEBUG    
    printf("JMP %d\n", ofs);
#endif    
}

/**
 * @brief Функция относительного перехода на смещение ofs, если ACC == NIL
 */
void jnt_inst()
{
    int ofs = fetch();
    if (acc_reg == NULLOBJ)
        pc_reg += ofs - 2;
#ifdef VMDEBUG
    printf("JNT %d ", ofs);
    PRINT(acc_reg);
#endif    
}

/**
 * @brief Функция, устанавливающая регистру ACC значение глобальной переменной с индексом i
 */
void global_ref_inst()
{
    int i = fetch();
    acc_reg = global_var_memory[i]; 
#ifdef VMDEBUG
    printf("GLOBAL-REF %d ", i);
    PRINT(acc_reg);
#endif    
}

/**
 * @brief Функция, устанавливающая глобальной переменной с индексом i значение регистра ACC
 */
void global_set_inst()
{
    int i = fetch();
    global_var_memory[i] = acc_reg;
#ifdef VMDEBUG
    printf("GLOBAL-SET %d ", i);
    PRINT(acc_reg);
#endif    
}

/**
 * @brief Функция, загружающая в ACC значение локальной переменной с индексом (текущего кадра активации)
 */
void local_ref_inst()
{
    int i = fetch();
    acc_reg = GET_ARRAY(frame_reg)->data[i + 2];
#ifdef VMDEBUG
    printf("LOCAL-REF %d ", i);
    PRINT(acc_reg);
#endif    
}

/**
 * @brief Функция, присваивающая локальной переменной i (текущего кадра активации) значение регистра ACC
 */
void local_set_inst()
{
    int i =  fetch();
    GET_ARRAY(frame_reg)->data[i + 2] = acc_reg;
#ifdef VMDEBUG
    printf("LOCAL-SET %d ", i);
    PRINT(acc_reg);
#endif    
}

/**
 * @brief Функция, загружающая в ACC значение локальной переменной с индексом j в кадре i (начиная от текущего)
 */
void deep_ref_inst()
{
    int frame_num = fetch();
    int var_num = fetch();
    object_t frame = frame_reg;
    for (int i = 0; i < frame_num; i++)
	frame = GET_ARRAY(frame)->data[0];
    acc_reg = GET_ARRAY(frame)->data[var_num + 2];
#ifdef VMDEBUG
    printf("DEEP-REF %d %d ", frame_num, var_num);
    PRINT(acc_reg);
#endif    
}

/**
 * @brief Функция, присваивающая локальной переменной j в кадре i значение регистра ACC
 */
void deep_set_inst()
{
    int frame_num = fetch();
    int var_num = fetch();
    object_t frame = frame_reg;
    for (int i = 0; i < frame_num; i++)
	frame = GET_ARRAY(frame)->data[0];
    GET_ARRAY(frame)->data[var_num + 2] = acc_reg;
#ifdef VMDEBUG
    printf("DEEP-SET %d %d ", frame_num, var_num);
    PRINT(acc_reg);
#endif    
}

/** 
 * @brief Помещает объект в стек
 */
static inline void push(object_t obj)
{
    if (stack_top < stack)
	error("stack overflow");
    else
    	*stack_top-- = obj;
}

/**
 * @brief Функция, добавляющая значение регистра ACC в стэк
 */
void push_inst()
{
    push(acc_reg);
#ifdef VMDEBUG
    printf("PUSH ");
    PRINT(acc_reg);
#endif    
}

/** 
 * Выталкивание значения из стека
 *
 * @return объект из стека
 */
static inline object_t pop()
{
    return *(++stack_top);
}

/**
 * @brief Функция, создающая новый кадр активации с числом аргументов n.
 * Извлекает из стека аргументы начиная с позиции 1 (0-й элемент остается в стеке)
 */
static inline void alloc(int n)
{
    array_t *ar = new_empty_array(n + 2);
    object_t frame = NEW_OBJECT(ARRAY, ar);
    ar->data[0] = frame_reg;
    if (frame_reg == NULLOBJ)
	ar->data[1] = 0;
    else
    ar->data[1] = (object_t)(GET_ARRAY(frame_reg)->data[1] + (1 << MARK_BIT));
    object_t fr = pop();
    for (int i = 0; i < n; i++)
	ar->data[n - i + 1] = pop();
    push(fr);
    frame_reg = frame;
}

void alloc_inst()
{
    int n =  fetch();
    alloc(n);
#ifdef VMDEBUG
    printf("ALLOC %d ", n);
    PRINT(frame_reg);
#endif    
}

/**
 * @brief Функция, собирающая последние n элементов из стека в список и добавляет его в стек
 */
void pack_inst()
{
    int n = fetch();
    object_t list = NULLOBJ;
    for (int i = 0; i < n; i++)
    	list = new_pair(pop(), list);
    push(list);
#ifdef VMDEBUG
    printf("PACK %d ", n);
    PRINT(list);
#endif    
}

/**
 * @brief Вызов подпрограммы
 * Функция, добавляющая адрес следующей инструкции в стэк и производит переход по смещению ofs
 */
static inline void call(int *addr)
{
    push((object_t)(pc_reg - program_memory << MARK_BIT));
    pc_reg = addr;
}

/**
 * Поиск символа в таблице символов по адресу
 */
object_t search_sym_table(object_t addr)
{
    object_t o = symbol_table;
    object_t p;
    while (o != NULLOBJ) {
	p = FIRST(o);
	if (TAIL(p) == addr)
	    return FIRST(p);
	o = TAIL(o);
    }
    return addr;
}

void reg_call_inst()
{
    int ofs = fetch();
    call(pc_reg + ofs - 2);
#ifdef DEBUG
    object_t args = NULLOBJ;
    array_t *a = GET_ARRAY(frame_reg);
    for (int i = 2; i < 3; i++)
	args = new_pair(a->data[i], args);
    debug_stack = new_pair(new_pair(search_sym_table(new_number(pc_reg - program_memory)),
				    args), debug_stack);
#endif

#ifdef VMDEBUG
    printf("REG-CALL %d\n", ofs);
#endif    
}

/**
 * @brief Возврат из подпрограммы
 * Функция, производящая переход на адрес из верхушки стэка, при этом удаляет этот адрес из стека
 */
void return_inst()
{
    pc_reg = program_memory + (pop() >> MARK_BIT);
#ifdef DEBUG
    debug_stack = TAIL(debug_stack);
#endif
#ifdef VMDEBUG
    printf("RETURN\n");
#endif    
}

/**
 * @brief Функция, добавляющая в регистр ACC объект замыкание с текущим кадром активации и смещением на код функции относительно текущего адреса ofs
 */
void fix_closure_inst()
{
    int ofs = fetch();
    int frame = fetch() - 1;
    int count;
    object_t fframe = frame_reg;
    if (fframe != NULLOBJ) {
	count = (GET_ARRAY(fframe)->data[1] >> MARK_BIT) - frame;
	for (int i = 0; i < count; i++)
	    fframe = GET_ARRAY(fframe)->data[0];
    }
    acc_reg = new_function(NULLOBJ, (pc_reg + ofs - program_memory - 3 << MARK_BIT), fframe, NULLOBJ);
#ifdef VMDEBUG
    printf("FIX-CLOSURE %d %d\n", ofs, frame);
#endif    
}

/**
 * @brief Функция, сохраняющая кадр активации в стеке
 */
void save_frame_inst()
{
    push(frame_reg);
#ifdef VMDEBUG
    printf("SAVE-FRAME ");
    PRINT(frame_reg);
#endif    
}

/**
 * @brief Функция, устанавливающая кадр активации с номером num относительно начала глубины вызовов
 */
void set_frame_inst()
{
    int num = fetch() - 1;
    object_t frame = frame_reg;
    int count;
#ifdef VMDEBUG
    printf("SET-FRAME %d ", num);
#endif    
    if (frame != NULLOBJ) {
	count = (GET_ARRAY(frame)->data[1] >> MARK_BIT) - num;
	for (int i = 0; i < count; i++)
	    frame = GET_ARRAY(frame)->data[0];
	frame_reg = frame;
    }
#ifdef VMDEBUG
    PRINT(frame_reg);
#endif    
}

/**
 * @brief Функция, восстанавливающая кадр активации из стека
 */
void restore_frame_inst()
{
    frame_reg = pop();
#ifdef VMDEBUG
    printf("RESTORE-FRAME ");
    PRINT(frame_reg);
#endif    
}

/**
 * @brief Применение объекта функции (примитива) fun к аргументам args
 */
void vm_apply(object_t fun, object_t args)
{
#ifdef VMDEBUG    
    printf("APPLY ");
    PRINT(fun);
    PRINT(args);
#endif
    int calls = 1;
    if (TYPE(fun) != FUNCTION)
	error("vm_apply: not function\n");
    function_t *f = GET_FUNCTION(fun);
    if (f->func != NULL) {
	acc_reg = call_form(f->func, args, f->nary, f->count, f->count);
	return;
    }
    int c = 0;
    while (args != NULLOBJ) {
	push(FIRST(args));
	args = TAIL(args);
	c++;
    }
    push(frame_reg);
    frame_reg = f->env;
    alloc(c);
    call(program_memory + (f->body >> MARK_BIT));
    do {
	c = fetch();
	if (c == REG_CALL)
	    calls++;
	else if (c == RETURN_OP)
	    calls--;
#ifdef VMDEBUG    
	printf("%d: ", pc_reg - program_memory);
#endif
	instructions[c]();
#ifdef BIGVMDEBUG
	printf("calls = %d, c = %d\n", calls, c);
	vm_dump();
#endif
#ifdef OS	
    } while (calls != 0);
#else    
    } while (working && calls != 0);
#endif
    frame_reg = pop();
#ifdef VMDEBUG    
	printf("end of apply, pop");
#endif
}

/**
 * @brief Функция, вызывающая примитив с номером n из таблицы примитивов с фиксированным числом аргументов
 */
void prim_inst()
{
    int n = fetch();
    object_t arg1, arg2, arg3, arg4, arg5;
#ifdef VMDEBUG
    printf("PRIM %d ", n);
#endif
    if (n == APPLY) {
	arg1 = pop();
	vm_apply(pop(), arg1);
    } else {
	struct prim *pr = &prims[n];
	switch (pr->args_count) {
	case 0:
	    acc_reg = ((func0_t)pr->func)();
	    break;
	case 1:
	    acc_reg = ((func1_t)pr->func)(pop());
	    break;
	case 2:
	    arg2 = pop();
	    arg1 = pop();
	    acc_reg = ((func2_t)pr->func)(arg1, arg2);
	    break;
	case 3:
	    arg3 = pop();
	    arg2 = pop();
	    arg1 = pop();
	    acc_reg = ((func3_t)pr->func)(arg1, arg2, arg3);
	    break;
	case 5:
	    arg5 = pop();
	    arg4 = pop();
	    arg3 = pop();
	    arg2 = pop();
	    arg1 = pop();
	    acc_reg = ((func5_t)pr->func)(arg1, arg2, arg3, arg4, arg5);
	    break;
	default:
	    printf("primitive with %d arguments", pr->args_count);
	    break;
	}
    }
#ifdef VMDEBUG
    PRINT(acc_reg);
#endif    
}

/**
 * @brief Функция, берет из стека нужное число аргументов, это число фиксированных аргументов + 1 (список переменных аргументов), вызывает функцию примитива с аргументами, результат записывается в ACC.
 */
void nprim_inst()
{
    int n = fetch();
#ifdef VMDEBUG
    printf("NPRIM %d ", n);
#endif    
    object_t args = pop();
    if (n == FUNCALL)
	vm_apply(pop(), args);
    else {
	struct prim *pr = &nprims[n];
	switch (pr->args_count) {
	case 0:
	    acc_reg = ((func1_t)pr->func)(args);
	    break;
	case 1:
	    acc_reg = ((func2_t)pr->func)(pop(), args);
	    break;
	default:
	    printf("nary primitive with %d arguments", pr->args_count);
	    break;
	}
    }
#ifdef VMDEBUG
    PRINT(acc_reg);
#endif    
}

/**
 * @brief остановка вм
 */
void halt()
{
#ifdef VMDEBUG
    printf("HALT\n");
#endif    
    working = 0;
}

void prim_closure()
{
    int n = fetch();
    acc_reg = new_prim_function((func0_t)prims[n].func, 0, prims[n].args_count);
#ifdef VMDEBUG
    printf("PRIM_CLOSURE %d\n", n);
#endif    
}

void nprim_closure()
{
    int n = fetch();
    acc_reg = new_prim_function((func0_t)nprims[n].func, 1, nprims[n].args_count);
#ifdef VMDEBUG
    printf("NPRIM_CLOSURE %d\n", n);
#endif    
}

void catch_inst()
{
    int ofs = fetch();
#ifdef VMDEBUG
    printf("CATCH %d\n", ofs);
#endif       
    if (catch_top < catch_stack)
	error("catch stack overflow");
    catch_top->label = acc_reg;
    catch_top->addr = pc_reg - program_memory + ofs - 2;
    catch_top->frame_reg = frame_reg;
    catch_top->stack_top = stack_top;
    catch_top--;
}

void throw_inst()
{
    object_t label = pop();
#ifdef VMDEBUG
    printf("THROW ");
    PRINT(label);
#endif       
    while (++catch_top < catch_stack + vm_stack_size)
	if (catch_top->label == label) {
	    pc_reg = program_memory + catch_top->addr;
	    frame_reg = catch_top->frame_reg;
	    stack_top = catch_top->stack_top;
	    return;
	}
    printf("label: ");
    PRINT(label);
    error("VM catch label not found");
}   

void pop_inst()
{
    acc_reg = pop();
#ifdef VMDEBUG
    printf("POP\n");
#endif
}

/** 
 * Вызов функции из объекта-замыкания
 * Стек: <frame> <func> <args>
 */
void func_call_inst()
{
    function_t *f = GET_FUNCTION(stack_top[2]);
    array_t *ar = new_empty_array(MAX_ARGS + 2);
    object_t frame = NEW_OBJECT(ARRAY, ar);
    frame_reg = f->env;
    ar->data[0] = frame_reg;
    if (frame_reg == NULLOBJ)
	ar->data[1] = 0;
    else
	ar->data[1] = (object_t)(GET_ARRAY(frame_reg)->data[1] + (1 << MARK_BIT));
    object_t args = stack_top[3];
    int count = 2;
    while (args != NULLOBJ) {
	ar->data[count++] = FIRST(args);
	args = TAIL(args);
    }
    frame_reg = frame;
    stack_top[3] = stack_top[1]; // Копируем frame
    stack_top += 2;
    call(program_memory + (f->body >> MARK_BIT));
#ifdef VMDEBUG
    printf("FUNC-CALL\n");
#endif
}

/** 
 * Проверка является ли объект функцией-замыканием
 * Стек: <func> <args>
 */
void check_prim_inst()
{
    acc_reg = NULLOBJ;
    if (GET_FUNCTION(stack_top[1])->func)
	acc_reg = 1 << MARK_BIT;
#ifdef VMDEBUG
    printf("CHECK-PRIM: ");
    PRINT(acc_reg);
#endif
}

/** 
 * Вызов замыкания примитива
 * Стек: <func> <args>
 */
void prim_call_inst()
{
    function_t *f = GET_FUNCTION(stack_top[1]);
    object_t args = stack_top[2];
    acc_reg = call_form(f->func, args, f->nary, f->count, f->count);
    stack_top += 2;
#ifdef VMDEBUG
    printf("PRIM-CALL: ");
    PRINT(acc_reg);
#endif
}

/** 
 * Останов машины и возврат из функции
 *
 * @return nil
 */
object_t halt_return()
{
    halt();
    return_inst();
    return NULLOBJ;
}

/**
 * @brief Запуск пользовательского обработчика прерывания
 */
void vm_run_int(object_t fun)
{
    push(NULLOBJ);
    push(fun);
    save_frame_inst();
    func_call_inst();
    working = 1;
    vm_run();
    restore_frame_inst();
}

/** 
 * Печать состояния виртуальной машины
 */
void vm_dump()
{
    object_t o;
    printf("--------vm_dump--------------\n");
    printf("ACC: ");
    PRINT(acc_reg);
    printf("FRAME: ");
    PRINT(frame_reg);
    printf("PC: %d\n", pc_reg - program_memory);
#ifndef MACHINE    
    printf("STACK: \n");
    for (int i = stack_top - stack + 1; i < vm_stack_size; i++) {
    	o = stack[i];
    	PRINT(o);
    }
#endif    
    printf("^^^^^^^^^^^^^^^^^^^^^^^^^\n");
}

/** 
 * Запустить скомпилированную функцию
 *
 * @param addr адрес функции
 * @param args список аргументов
 *
 * @return возвращаемое значение функции
 */
object_t vm_run_func(int addr, object_t args)
{
    object_t func = new_function(NULLOBJ, addr << MARK_BIT, frame_reg, NULLOBJ);
    vm_apply(func, args);
    free_function(GET_FUNCTION(func));
    return acc_reg;
}

#ifdef VM
/** 
 * Сборка мусора при работе виртуальной машины
 */
void garbage_collect()
{
    int i;
    object_t *c;
    vm_catch_t *ct;
    extern int total_arrays;
    extern object_t consts;
    extern object_t static_bind[];
#ifdef VMDEBUG
    printf("VM garbage collect: arrays = %d\n", total_arrays);
    //    printf("mark const\n");
#endif
#ifdef DEBUG
    mark_object(debug_stack);
#endif
    mark_object(consts);
    mark_object(symbol_table);
    for (i = 0, c = static_bind; i < last_static; i++)
	mark_object(*c++);    
    for (i = 0, c = global_var_memory; i < global_var_count; i++)
	mark_object(*c++);
    //    printf("mark stack\n");
    if (stack != NULL && stack_top != NULL)
        for (i = stack_top - stack + 1, c = stack_top + 1; i < vm_stack_size; i++)
            mark_object(*c++);
    if (catch_stack != NULL && catch_top != NULL)
        for (i = catch_top - catch_stack + 1, ct = catch_top + 1; i < vm_stack_size; i++, ct++) {
            mark_object(ct->label);
            /* mark_object(ct->frame_reg); */
            /* for (i = ct->stack_top - stack + 1, c = stack_top + 1; i < vm_stack_size; i++) */
            /*     mark_object(*c++); */
        }
    //    printf("mark registers\n");
    mark_object(acc_reg);
    mark_object(frame_reg);
    mark_object(func_reg);
    threads_gc_mark_vm();
    //    printf("sweep\n");
    sweep();
#ifdef VMDEBUG
    printf("VM garbage collect done: arrays = %d\n", total_arrays);
#endif
    total_arrays = 0;
}
#endif

/**
 * @brief Запускает виртуальную машину
 */
void vm_run()
{
    extern int total_arrays;
    while (working == 1)
    {
#ifdef VMDEBUG    
	printf("%d: ", pc_reg - program_memory);
#endif
	instructions[fetch()]();
#ifdef BIGDEBUG    
	vm_dump();
#endif
    }
}

/** 
 * Проверка есть ли обработчик catch с именем 'error.
 * Если есть, то выполняется переход throw на него
 *
 * @param str 
 *
 * @return nil
 */
object_t check_vm_error_handler(object_t str)
{
    if (catch_stack == NULL || catch_top == NULL)
        return NULLOBJ;
    for (int i = catch_top - catch_stack + 1; i < vm_stack_size; i++) {
        object_t label = catch_stack[i].label;
        if (TYPE(label) == SYMBOL && !strcmp(GET_SYMBOL(label)->str, "ERROR")) {
            push(label);
	    throw_inst();
            return str;
        }
    }
    return NULLOBJ;
}
