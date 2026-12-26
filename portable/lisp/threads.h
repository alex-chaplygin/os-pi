#ifndef THREADS_H
#define THREADS_H

#include "objects.h"
#include "cont.h"
#ifdef VM
#include "vm.h"
#endif

/// Индексы сохраняемых регистров процессора (и регистров VM в режиме -DVM)
enum {
    _AX,
    _BX,
    _CX,
    _DX,
    _SI,
    _DI,
    _BP,
    _SP,
#ifndef X32
    _R8,
    _R9,
    _R10,
    _R11,
    _R12,
    _R13,
    _R14,
    _R15,
#endif
    _IP,
    _FLAGS,
#ifdef VM
    _VM_PC,
    _VM_ACC,
    _VM_FRAME,
    _VM_FUNC,
    _VM_SP,
    _VM_CATCH_SP,
#endif
    NUM_REGS
};

/// Тип исполнения потока
typedef enum {
    THREAD_INTERP,		/**< Поток интерпретатора (eval) */
    THREAD_VM			/**< Поток виртуальной машины (байткод) */
} ThreadType;

/// Состояния потока исполнения
typedef enum {
    RUNNING,			/**< Поток готов к выполнению */
    PAUSED			/**< Поток приостановлен (ждет семафора) */
} ThreadState;

/// Семафор с очередью ждущих потоков.
typedef struct sem_s
{
    int count;			/**< Свободные разрешения */
    struct thread_s *head;	/**< Первый ждущий поток (NULL - очередь пуста) */
    struct thread_s *tail;	/**< Последний ждущий поток */
    int free;			/**< Если 1 - слот семафора свободен */
    struct sem_s *next;		/**< Следующий свободный слот в free_sems */
} sem_t;

/// Поток исполнения
/// Массив regs должен оставаться первым полем структуры (смещение 0 для x86/switch.asm)
typedef struct thread_s
{
    object_t regs[NUM_REGS];		/**< Регистры процессора */

    object_t function;			/**< Функция потока (лямбда) */
    object_t result;			/**< Результат выполнения */

    object_t current_env;		/**< Локальные переменные */
    object_t func_env;			/**< Локальные функции */
    object_t **protected;		/**< Выделенный массив для protected */
    int last_protected;			/**< Индекс стека защищенных объектов GC */

    continuation_t *tagbody_buffers;	/**< Выделенный массив для tagbody */
    catch_t *catch_buffers;		/**< Выделенный массив для catch */
    int tb_index_buf;			/**< Индекс кадра tagbody */
    int ct_index_buf;			/**< Индекс кадра catch */

    void *stack;			/**< Выделенный стек C (stack base / buffer) */

    int free; // Если 1 - слот потока свободен

    struct thread_s *next; // указатель на следующий поток
    struct thread_s *prev; // указатель на предыдущий поток

    ThreadState state;			/**< Состояние потока (RUNNING, PAUSED) */
    object_t debug_stack;		/**< Отладочный стек вызовов потока (DEBUG) */

    // Очередь ждущих семафора (интрузивный двусвязный список).
    sem_t *waiting_on;			/**< Семафор, на котором поток стоит (NULL - не ждет) */
    struct thread_s *wait_prev;	/**< Предыдущий ждущий в очереди семафора */
    struct thread_s *wait_next;	/**< Следующий ждущий в очереди семафора */

    ThreadType type;			/**< Тип исполнения (THREAD_INTERP / THREAD_VM) */
#ifdef VM
    object_t *vm_stack;			/**< База стека VM (NULL для THREAD_INTERP) */
    vm_catch_t *vm_catch_stack;		/**< База стека catch VM */
    int vm_stack_size;			/**< Размер стека VM в элементах */
#endif
} thread_t;

/// Максимальное количество потоков
#define MAX_THREADS 64
/// Максимальное количество семафоров
#define MAX_SEMS 32
/// Максимальный размер стека потока
#define MAX_THREAD_STACK_SIZE (16 * 1024)

thread_t *get_thread(object_t thread_id);
int get_thread_id(object_t thread_id);
object_t current_thread_id();
object_t thread_spawn(object_t fun);
object_t thread_yield();
object_t thread_wait(object_t thread_id);
object_t thread_pause(object_t thread_id);
object_t thread_resume(object_t thread_id);
object_t thread_state(object_t thread_id);
object_t thread_kill(object_t thread_id);

// Семафоры: механизмы реализованы на C, из Lisp доступны
// только примитивы SEM-CREATE, SEM-WAIT, SEM-SIGNAL
object_t sem_create(object_t count);
object_t sem_wait(object_t sem_id);
object_t sem_signal(object_t sem_id);
void init_threads();

extern thread_t *dead_threads;

int save_regs(thread_t *from);
void restore_regs(thread_t *to);
void free_dead_threads();
void kill_current_thread();
void thread_finish(object_t result);
void thread_on_error();
void threads_gc_mark_vm();

#endif
