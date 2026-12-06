#include <stdio.h>
#include <setjmp.h>
#include <stdarg.h>
#include <string.h>
#include "objects.h"
#include "cont.h"
#include "eval.h"

extern jmp_buf repl_buf;

void print_debug_lines();

/**
 * Проверка обработчика системных ошибок
 */
int check_error_handler(object_t str)
{
    extern catch_t catch_buffers[MAX_CATCH_SIZE];
    extern int ct_index_buf;
    for (int i = ct_index_buf; i < MAX_CATCH_SIZE; i++) {
        object_t tag = catch_buffers[i].tag;
        if (TYPE(tag) == SYMBOL && !strcmp(GET_SYMBOL(tag)->str, "ERROR")) {
            throw(tag, str);
            return 1;
        }
    }
    return 0;
}

/**
 * Вывод сообщения об ошибке
 *
 * @param str форматная строка "%d %x"
 */
void error(char *str, ...)
{
    if (check_error_handler(NEW_STRING(str)))
        return;
#ifdef VM
    object_t check_vm_error_handler(object_t str);
    if (check_vm_error_handler(NEW_STRING(str)))
        return;
#endif
#ifdef OS
    void set_cursor(int x, int y);
    set_cursor(0, 0);
    char *vals;
    vals = (char *)&str;
#else
    va_list vals;
    va_start(vals, str);
#endif
    if (str[0] != '\0') {
        vprintf(str, vals);
        va_end(vals);
        putchar('\n');
#ifdef DEBUG
	print_debug_stack();
        debug_stack = NULLOBJ;
	extern object_t current_env;
	printf("env: ");
	PRINT(current_env);
#endif
    }
    longjmp(repl_buf, 1);
}

/**
 * Вывод сообщения об ошибке для парсера и лексера
 * 
 * @param str строка с сообщением об ошибке
 */
void parser_error(char *str, ...)
{
    extern int current_line;
    extern int current_column;
    va_list(vals);
    va_start(vals, str);
    print_debug_lines();
    if (str[0] != '\0') {
    printf("%d:%d: ", current_line, current_column - 1);
	vprintf(str, vals);
	va_end(vals);
	putchar('\n');
    }
    longjmp(repl_buf,1);
}
