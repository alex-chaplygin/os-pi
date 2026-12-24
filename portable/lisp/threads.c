#include <stdlib.h>
#include <stddef.h>
#include <stdint.h>
#include "objects.h"
#include "bind.h"
#include "threads.h"
#include "symbols.h"
#include "eval.h"
#include "alloc.h"

extern object_t current_env;
extern object_t func_env;
extern int last_protected;
extern int tb_index_buf;
extern int ct_index_buf;
extern continuation_t *tagbody_buffers;
extern catch_t *catch_buffers;

/// Хранилище структур потоков
thread_t threads[MAX_THREADS];

/// Стек неинициализированных свободных слотов потоков
thread_t *free_threads = NULL;
/// Количество активных потоков в кольце планировщика
int total_threads = 1;
/// Указатель на текущий выполняемый поток
thread_t *current_thread = threads;

/// Хранилище структур семафоров
sem_t sems[MAX_SEMS];
/// Стек свободных слотов семафоров
static sem_t *free_sems = NULL;

/**
 * Выделяет динамическую память для буферов потока
 *
 * @param thread - указатель на структуру потока
 */
void alloc_thread(thread_t *thread)
{
    thread->protected = alloc_region(sizeof(object_t *) * MAX_PROTECTED);
    thread->tagbody_buffers = alloc_region(sizeof(continuation_t) * MAX_TAGBODY_SIZE);
    thread->catch_buffers = alloc_region(sizeof(catch_t) * MAX_CATCH_SIZE);
    thread->stack = alloc_region(MAX_THREAD_STACK_SIZE);
#ifdef VM
    thread->vm_stack = NULL;
    thread->vm_catch_stack = NULL;
    thread->vm_stack_size = 0;
#endif
}

/// Стек завершенных (мертвых) потоков, ожидающих очистки или переиспользования
thread_t *dead_threads = NULL;

/**
 * Освобождает динамическую память буферов и стека потока
 *
 * @param thread - указатель на структуру потока
 */
void free_thread(thread_t *thread)
{
    free_region(thread->protected);
    free_region(thread->tagbody_buffers);
    free_region(thread->catch_buffers);
    free_region(thread->stack);
    thread->protected = NULL;
    thread->tagbody_buffers = NULL;
    thread->catch_buffers = NULL;
    thread->stack = NULL;
#ifdef VM
    if (thread->vm_stack != NULL)
        free_region(thread->vm_stack);
    if (thread->vm_catch_stack != NULL)
        free_region(thread->vm_catch_stack);
    thread->vm_stack = NULL;
    thread->vm_catch_stack = NULL;
    thread->vm_stack_size = 0;
#endif
}

/**
 * Освобождает динамическую память всех завершенных потоков в dead_threads
 * и возвращает их в список свободных потоков free_threads.
 */
void free_dead_threads()
{
    while (dead_threads != NULL)
    {
        thread_t *t = dead_threads;
        dead_threads = dead_threads->next;
        free_thread(t);
        t->next = free_threads;
        t->prev = NULL;
        t->free = 1;
        free_threads = t;
    }
}

/**
 * Сохраняет контекст интерпретатора текущего потока
 *
 * @param from - поток, контекст которого сохраняется
 */
void save_env(thread_t *from)
{
    from->current_env = current_env;
    from->func_env = func_env;
    from->last_protected = last_protected;
    from->tb_index_buf = tb_index_buf;
    from->ct_index_buf = ct_index_buf;
#ifdef DEBUG
    from->debug_stack = debug_stack;
#endif
#ifdef VM
    if (from->type == THREAD_VM)
    {
        from->regs[_VM_PC] = (object_t)pc_reg;
        from->regs[_VM_ACC] = acc_reg;
        from->regs[_VM_FRAME] = frame_reg;
        from->regs[_VM_FUNC] = func_reg;
        from->regs[_VM_SP] = (object_t)stack_top;
        from->regs[_VM_CATCH_SP] = (object_t)catch_top;
        from->vm_stack = stack;
        from->vm_catch_stack = catch_stack;
        from->vm_stack_size = vm_stack_size;
    }
#endif
}

/**
 * Восстанавливает контекст интерпретатора целевого потока
 *
 * @param to - поток, контекст которого восстанавливается
 */
void restore_env(thread_t *to)
{
    current_env = to->current_env;
    func_env = to->func_env;
    protected = to->protected;
    last_protected = to->last_protected;
    tb_index_buf = to->tb_index_buf;
    tagbody_buffers = to->tagbody_buffers;
    catch_buffers = to->catch_buffers;
    ct_index_buf = to->ct_index_buf;
#ifdef DEBUG
    debug_stack = to->debug_stack;
#endif
#ifdef VM
    if (to->type == THREAD_VM)
    {
        pc_reg = (int *)to->regs[_VM_PC];
        acc_reg = to->regs[_VM_ACC];
        frame_reg = to->regs[_VM_FRAME];
        func_reg = to->regs[_VM_FUNC];
        stack = to->vm_stack;
        stack_top = (object_t *)to->regs[_VM_SP];
        catch_stack = to->vm_catch_stack;
        catch_top = (vm_catch_t *)to->regs[_VM_CATCH_SP];
        vm_stack_size = to->vm_stack_size;
    }
    else
    {
        catch_stack = NULL;
        catch_top = NULL;
    }
#endif
}

/**
 * Переключает контекст между двумя потоками.
 * Сохраняет окружение и регистры потока prev, переключает current_thread на next,
 * восстанавливает окружение next и передает управление через restore_regs.
 * При возобновлении потока prev очищает память завершенного потока (если был).
 *
 * @param prev - текущий поток
 * @param next - целевой поток
 */
static void switch_context(thread_t *prev, thread_t *next)
{
    save_env(prev);
    restore_env(next);
    current_thread = next;
    if (save_regs(prev) == 0)
        restore_regs(next);
}

/**
 * Завершает выполнение потока после возврата из eval.
 * Вызывается из kill_current_thread.
 *
 * @param result - результат вычисления выражения функцией eval
 */
void thread_finish(object_t result)
{
    current_thread->result = result;
    thread_kill(new_number(current_thread - threads));
}

/**
 * Получает указатель на поток по его идентификатору
 *
 * @param thread_id - идентификатор потока
 *
 * @return Указатель на поток
 */
thread_t *get_thread(object_t thread_id)
{
    int id = get_thread_id(thread_id);
    return threads + id;
}

/**
 * Получает идентификатор потока из объекта
 *
 * @param thread_id - объект идентификатора потока
 *
 * @return Идентификатор потока
 */
int get_thread_id(object_t thread_id)
{
    if (!IS_NUMBER(thread_id))
        error("get_thread: thread_id is not a number");
    int id = get_value(thread_id);
    if (id < 0 || id >= MAX_THREADS)
        error("get_thread: invalid thread id");
    return id;
}

/**
 * Возвращает идентификатор текущего выполняемого потока
 *
 * @return Идентификатор потока (Lisp-число)
 */
object_t current_thread_id()
{
    return new_number(current_thread - threads);
}

#ifdef VM
/**
 * Точка входа скомпилированного VM-потока: выполняет замыкание fun
 * до его возврата и завершает поток с результатом из acc_reg.
 *
 * @param fun - скомпилированная функция потока
 */
static void vm_thread_entry(object_t fun)
{
    vm_apply(fun, NULLOBJ);
    thread_finish(acc_reg);
}
#endif

/**
 * Создает новый поток и ставит в конец очереди потоков
 *
 * @param fun - функция потока (лямбда или выражение)
 *
 * @return ID созданного потока
 */
object_t thread_spawn(object_t fun)
{
    thread_t *thread = NULL;

    if (dead_threads != NULL)
    {
        // Переиспользуем готовый мертвый поток (буферы уже выделены)
        thread = dead_threads;
        dead_threads = dead_threads->next;

        // Очищаем все остальные накопившиеся мертвые потоки и пополняем free_threads
        free_dead_threads();
    }
    else if (free_threads != NULL)
    {
        // Первый запуск слота - выделяем динамические буферы
        thread = free_threads;
        free_threads = free_threads->next;
        alloc_thread(thread);
    }
    else
    {
        error("Error: out of memory: threads");
    }

    thread->next = current_thread;
    thread->prev = current_thread->prev;
    current_thread->prev->next = thread;
    current_thread->prev = thread;

    thread->last_protected = 0;
    thread->tb_index_buf = 0;
    thread->ct_index_buf = MAX_CATCH_SIZE;
    thread->current_env = current_env;
    thread->func_env = func_env;

    thread->free = 0;
    thread->state = RUNNING;
    thread->debug_stack = NULLOBJ;
    thread->function = fun;
    thread->result = 0;

    thread->waiting_on = NULL;
    thread->wait_prev = NULL;
    thread->wait_next = NULL;

    // Определяем тип потока: скомпилированная VM-функция имеет числовой адрес body
#ifdef VM
    int is_vm = (TYPE(fun) == FUNCTION && TYPE(GET_FUNCTION(fun)->body) == NUMBER);
    thread->type = is_vm ? THREAD_VM : THREAD_INTERP;
#else
    thread->type = THREAD_INTERP;
#endif

    // Для VM-потока запускаем vm_thread_entry(fun);
    // для FUNCTION интерпретатора — funcall(fun, NULLOBJ);
    // для произвольного Lisp-выражения — eval(fun, current_env)
    object_t entry = (object_t)eval;
    object_t arg1 = fun;
    object_t arg2 = current_env;
#ifdef VM
    if (thread->type == THREAD_VM)
    {
        if (thread->vm_stack == NULL)
        {
            thread->vm_stack_size = VM_THREAD_STACK_SIZE;
            thread->vm_stack = alloc_region(sizeof(object_t) * VM_THREAD_STACK_SIZE);
            thread->vm_catch_stack = alloc_region(sizeof(vm_catch_t) * VM_THREAD_STACK_SIZE);
        }
        thread->regs[_VM_PC] = (object_t)program_memory;
        thread->regs[_VM_ACC] = NULLOBJ;
        thread->regs[_VM_FRAME] = NULLOBJ;
        thread->regs[_VM_FUNC] = NULLOBJ;
        thread->regs[_VM_SP] = (object_t)(thread->vm_stack + thread->vm_stack_size - 1);
        thread->regs[_VM_CATCH_SP] = (object_t)(thread->vm_catch_stack + thread->vm_stack_size - 1);
        entry = (object_t)vm_thread_entry;
        arg2 = NULLOBJ;
    }
    else
#endif
    if (TYPE(fun) == FUNCTION)
    {
        entry = (object_t)funcall;
        arg2 = NULLOBJ;
    }

    // Инициализация первого кадра стека и регистров для запуска потока
#ifndef X32
    void *stack_top = (char *)thread->stack + MAX_THREAD_STACK_SIZE;
    void **sp = (void **)((uintptr_t)stack_top & ~15UL);
    *(--sp) = (void *)kill_current_thread; // адрес возврата при ret из eval/funcall
    thread->regs[_SP] = (object_t)sp;
    thread->regs[_IP] = entry;
    thread->regs[_DI] = arg1; // 1-й аргумент (fun)
    thread->regs[_SI] = arg2; // 2-й аргумент (current_env или NULLOBJ)
    thread->regs[_DX] = 0;
    thread->regs[_AX] = 0;
    thread->regs[_BX] = 0;
    thread->regs[_CX] = 0;
    thread->regs[_BP] = 0;
    thread->regs[_R8] = 0;
    thread->regs[_R9] = 0;
    thread->regs[_R10] = 0;
    thread->regs[_R11] = 0;
    thread->regs[_R12] = 0;
    thread->regs[_R13] = 0;
    thread->regs[_R14] = 0;
    thread->regs[_R15] = 0;
    thread->regs[_FLAGS] = 0x202; // IF = 1
#else
    void **sp = (void **)((char *)thread->stack + MAX_THREAD_STACK_SIZE);
    *(--sp) = (void *)arg2;                // 2-й аргумент
    *(--sp) = (void *)arg1;                // 1-й аргумент
    *(--sp) = (void *)kill_current_thread; // адрес возврата при ret из eval/funcall
    thread->regs[_SP] = (object_t)sp;
    thread->regs[_IP] = entry;
    thread->regs[_AX] = 0;
    thread->regs[_BX] = 0;
    thread->regs[_CX] = 0;
    thread->regs[_DX] = 0;
    thread->regs[_SI] = 0;
    thread->regs[_DI] = 0;
    thread->regs[_BP] = 0;
    thread->regs[_FLAGS] = 0x202; // IF = 1
#endif

    total_threads++;

    return new_number(thread - threads);
}

/**
 * Ищет следующий поток в состоянии RUNNING, начиная с потока from.
 * Остановленные (PAUSED) потоки пропускаются, но остаются в кольце,
 * поэтому thread_resume не перестраивает списки.
 *
 * @param from - поток, после которого начинается поиск (сам не рассматривается)
 *
 * @return Указатель на готовый к выполнению поток или NULL, если готовых нет
 */
static thread_t *next_ready_thread(thread_t *from)
{
    for (thread_t *t = from->next; t != from; t = t->next)
        if (t->state == RUNNING)
            return t;
    return NULL;
}

/**
 * Передает управление другому потоку
 *
 * @return NULLOBJ
 */
object_t thread_yield()
{
    free_dead_threads();

    thread_t *next_thread = next_ready_thread(current_thread);
    if (next_thread == NULL)
    {
        if (current_thread->state == PAUSED)
            error("thread_yield: no runnable threads");
        return NULLOBJ;
    }

    switch_context(current_thread, next_thread);

    free_dead_threads();
    return NULLOBJ;
}

/**
 * Ожидает завершения одного или нескольких потоков
 *
 * @param thread_id - идентификатор потока
 * @return Результат выполнения (объект или массив объектов результатов)
 */
object_t thread_wait(object_t thread_id)
{
    thread_t *thread = get_thread(thread_id);
    error("thread_wait: not implemented");
    return 0;
}

/**
 * Приостанавливает поток: планировщик будет пропускать его при
 * выборе следующего потока. Поток остается в кольце активных
 * потоков, поэтому возобновление не перестраивает списки.
 * Если приостанавливается текущий поток, немедленно переключается
 * на следующий готовый поток (при отсутствии готовых возбуждает ошибку).
 *
 * @param thread_id - идентификатор потока
 *
 * @return NULLOBJ
 */
object_t thread_pause(object_t thread_id)
{
    thread_t *thread = get_thread(thread_id);
    if (thread == NULL)
        error("thread_pause: null pointer: obj");
    if (thread->free)
        error("thread_pause: thread is free");

    if (current_thread == thread)
    {
        free_dead_threads();

        thread_t *next_thread = next_ready_thread(thread);
        if (next_thread == NULL)
            error("thread_pause: no runnable threads");

        thread->state = PAUSED;
        switch_context(current_thread, next_thread);

        free_dead_threads();
        return NULLOBJ;
    }

    thread->state = PAUSED;
    return NULLOBJ;
}

/**
 * Возобновляет приостановленный поток: он перестает игнорироваться
 * планировщиком и снова получает управление. Повторный вызов на
 * работающем потоке ничего не меняет.
 *
 * @param thread_id - идентификатор потока
 *
 * @return NULLOBJ
 */
object_t thread_resume(object_t thread_id)
{
    thread_t *thread = get_thread(thread_id);
    if (thread == NULL)
        error("thread_resume: null pointer: obj");
    if (thread->free)
        error("thread_resume: thread is free");
    thread->state = RUNNING;
    return NULLOBJ;
}

/**
 * Возвращает состояние потока в виде символа:
 * RUNNING - поток готов к выполнению;
 * PAUSED - поток остановлен (например, ждет семафора);
 * FREE - слот свободен (поток завершен или убит).
 * Позволяет Lisp-коду проверять живость потока, например,
 * фильтровать мертвых ждущих в очереди семафора.
 *
 * @param thread_id - идентификатор потока
 *
 * @return Символ RUNNING, PAUSED или FREE
 */
object_t thread_state(object_t thread_id)
{
    thread_t *thread = get_thread(thread_id);
    if (thread->free)
        return NEW_SYMBOL("FREE");
    if (thread->state == RUNNING)
        return NEW_SYMBOL("RUNNING");
    return NEW_SYMBOL("PAUSED");
}

/**
 * Отцепляет поток от очереди ждущих семафора, на котором он стоит.
 * Вызывается при завершении потока (thread_kill) и при аварийном
 * восстановлении (thread_on_error), поэтому в очередях семафоров
 * никогда не остается мертвых идентификаторов. Идемпотентна.
 *
 * @param t - поток
 */
static void unlink_waiter(thread_t *t)
{
    sem_t *s = t->waiting_on;
    if (s == NULL)
        return;
    if (t->wait_prev != NULL)
        t->wait_prev->wait_next = t->wait_next;
    else
        s->head = t->wait_next;
    if (t->wait_next != NULL)
        t->wait_next->wait_prev = t->wait_prev;
    else
        s->tail = t->wait_prev;
    t->waiting_on = NULL;
    t->wait_prev = NULL;
    t->wait_next = NULL;
}

/**
 * Получает указатель на семафор по его идентификатору
 *
 * @param sem_id - объект идентификатора семафора
 * @param who - имя вызывающей функции для сообщения об ошибке
 *
 * @return Указатель на семафор
 */
static sem_t *get_sem(object_t sem_id, char *who)
{
    if (!IS_NUMBER(sem_id))
        error("%s: id is not a number", who);
    int id = get_value(sem_id);
    if (id < 0 || id >= MAX_SEMS)
        error("%s: invalid semaphore id", who);
    if (sems[id].free)
        error("%s: invalid semaphore", who);
    return sems + id;
}

/**
 * Создает семафор с заданным числом начальных разрешений.
 * Семафоры не уничтожаются: слоты не возвращаются до перезапуска системы.
 *
 * @param count - начальное число разрешений (неотрицательное)
 *
 * @return Идентификатор семафора (Lisp-число)
 */
object_t sem_create(object_t count)
{
    if (!IS_NUMBER(count))
        error("sem_create: count is not a number");
    if (free_sems == NULL)
        error("sem_create: out of memory: semaphores");
    int n = get_value(count);
    if (n < 0)
        error("sem_create: negative count");

    sem_t *s = free_sems;
    free_sems = free_sems->next;
    s->count = n;
    s->head = NULL;
    s->tail = NULL;
    s->free = 0;
    return new_number(s - sems);
}

/**
 * Захватывает разрешение семафора. Если свободные разрешения есть,
 * счетчик уменьшается и выполнение продолжается немедленно
 * (кооперативная многозадачность делает это атомарным - вытеснения нет).
 * Иначе поток становится в очередь ждущих и паркуется: управление
 * вернется в точку после захвата, когда другой поток передаст
 * разрешение через sem_signal.
 *
 * Тупик проверяется до постановки в очередь: если разрешений нет и
 * готовых к выполнению потоков тоже нет, ожидание бессмысленно -
 * разбудить некому.
 *
 * @param sem_id - идентификатор семафора
 *
 * @return NULLOBJ
 */
object_t sem_wait(object_t sem_id)
{
    sem_t *s = get_sem(sem_id, "sem_wait");
    if (s->count > 0)
    {
        s->count--;
        return NULLOBJ;
    }
    if (next_ready_thread(current_thread) == NULL)
        error("sem_wait: no runnable threads");

    // встаем в очередь ждущих (в хвост - строгое FIFO)
    thread_t *self = current_thread;
    self->waiting_on = s;
    self->wait_prev = s->tail;
    self->wait_next = NULL;
    if (s->head == NULL)
        s->head = self;
    else
        s->tail->wait_next = self;
    s->tail = self;

    // парковка: управление вернется сюда только после sem_signal;
    // разрешение передано напрямую, счетчик не затрагивается
    return thread_pause(current_thread_id());
}

/**
 * Освобождает разрешение семафора: напрямую будит первого ждущего
 * (передача разрешения без изменения счетчика), а при отсутствии
 * ждущих накапливает разрешение в счетчике.
 *
 * @param sem_id - идентификатор семафора
 *
 * @return NULLOBJ
 */
object_t sem_signal(object_t sem_id)
{
    sem_t *s = get_sem(sem_id, "sem_signal");

    thread_t *w = s->head;
    if (w == NULL)
    {
        s->count++;
        return NULLOBJ;
    }

    // забираем первого ждущего из очереди
    s->head = w->wait_next;
    if (s->head == NULL)
        s->tail = NULL;
    else
        s->head->wait_prev = NULL;
    w->waiting_on = NULL;
    w->wait_prev = NULL;
    w->wait_next = NULL;

    thread_resume(new_number(w - threads));
    return NULLOBJ;
}

/**
 * Завершает поток
 *
 * @param thread_id - идентификатор потока
 * @return NULLOBJ
 */
object_t thread_kill(object_t thread_id)
{
    thread_t *thread = get_thread(thread_id);
    if (thread == NULL)
        error("thread_kill: null pointer: obj");
    if (thread->free)
        return NULLOBJ;
    if (thread == threads) // если это главный поток
        error("thread_kill: cannot kill main thread");

    // Если убивается текущий поток, заранее ищем готовый поток для
    // переключения (до исключения из кольца, чтобы при ошибке тупика
    // кольцо осталось согласованным)
    thread_t *next_thread = NULL;
    if (current_thread == thread)
    {
        next_thread = next_ready_thread(thread);
        if (next_thread == NULL)
            error("thread_kill: no runnable threads");
    }

    // отцепляем завершаемый поток от очереди ждущих семафора:
    // в очередях семафоров не остается мертвых идентификаторов
    unlink_waiter(thread);

    // удаляем поток из списка активных потоков
    thread->prev->next = thread->next;
    thread->next->prev = thread->prev;
    total_threads--;

    // помещаем поток в стек мертвых потоков для переиспользования
    thread->free = 1;
    thread->next = dead_threads;
    thread->prev = NULL;
    dead_threads = thread;

    // переключаемся на готовый поток, если текущий поток был убит
    if (current_thread == thread)
    {
        current_thread = next_thread;
        restore_env(next_thread);
        restore_regs(next_thread);
    }
    return NULLOBJ;
}

/**
 * Обрабатывает неперехваченную ошибку с учетом текущего потока.
 * Для главного потока сбрасывает индексы буферов перед возвратом в REPL.
 * Для фонового потока завершает только упавший поток и передает управление
 * следующему готовому потоку (при отсутствии готовых возобновляет главный).
 */
void thread_on_error()
{
    if (current_thread == NULL || current_thread == threads)
    {
        last_protected = 0;
        tb_index_buf = 0;
        ct_index_buf = MAX_CATCH_SIZE;
        free_dead_threads();
        return;
    }

    if (next_ready_thread(current_thread) == NULL)
    {
        // главный поток может стоять в очереди семафора:
        // принудительное пробуждение отцепляет его от очереди
        unlink_waiter(&threads[0]);
        threads[0].state = RUNNING;
    }

    thread_kill(current_thread_id());
}

/**
 * Инициализация главного потока (нулевого слота) и его буферов
 */
static void init_main_thread()
{
    current_thread = threads;
    current_thread->free = 0;
    current_thread->state = RUNNING;
    current_thread->debug_stack = NULLOBJ;
    current_thread->next = current_thread;
    current_thread->prev = current_thread;
    current_thread->waiting_on = NULL;
    current_thread->wait_prev = NULL;
    current_thread->wait_next = NULL;

    alloc_thread(current_thread);

    protected = current_thread->protected;
    tagbody_buffers = current_thread->tagbody_buffers;
    catch_buffers = current_thread->catch_buffers;

#ifdef VM
    current_thread->type = THREAD_VM;
    current_thread->vm_stack = stack;
    current_thread->vm_catch_stack = catch_stack;
    current_thread->vm_stack_size = vm_stack_size;
#else
    current_thread->type = THREAD_INTERP;
#endif

    total_threads = 1;
}

/**
 * Помечает для сборщика мусора стеки и регистры всех неактивных VM-потоков
 */
void threads_gc_mark_vm()
{
#ifdef VM
    for (int i = 0; i < MAX_THREADS; i++)
    {
        thread_t *t = threads + i;
        if (t == current_thread || t->free || t->type != THREAD_VM)
            continue;
        mark_object(t->function);
        mark_object(t->regs[_VM_ACC]);
        mark_object(t->regs[_VM_FRAME]);
        mark_object(t->regs[_VM_FUNC]);
        if (t->vm_stack != NULL)
        {
            object_t *sp = (object_t *)t->regs[_VM_SP];
            for (int j = sp - t->vm_stack + 1; j < t->vm_stack_size; j++)
                mark_object(t->vm_stack[j]);
        }
        if (t->vm_catch_stack != NULL)
        {
            vm_catch_t *ct = (vm_catch_t *)t->regs[_VM_CATCH_SP];
            for (int j = ct - t->vm_catch_stack + 1; j < t->vm_stack_size; j++)
                mark_object(t->vm_catch_stack[j].label);
        }
    }
#endif
}

/**
 * Инициализация стека свободных слотов семафоров
 */
static void init_sems()
{
    free_sems = sems;
    sem_t *free_sem;
    for (free_sem = free_sems; free_sem < sems + MAX_SEMS - 1; free_sem++)
    {
        free_sem->next = free_sem + 1;
        free_sem->free = 1;
    }
    free_sem->next = NULL;
    free_sem->free = 1;
}

/**
 * Инициализация стека свободных слотов потоков (кроме главного)
 */
static void init_free_threads()
{
    free_threads = threads + 1;
    thread_t *free_thread;
    for (free_thread = free_threads; free_thread < threads + MAX_THREADS - 1; free_thread++)
    {
        free_thread->next = free_thread + 1;
        free_thread->free = 1;
    }
    free_thread->next = NULL;
    free_thread->free = 1;
}

/**
 * Инициализация потоков и семафоров
 */
void init_threads()
{
    free_dead_threads();
    dead_threads = NULL;
    register_func("THREAD-SPAWN", (func0_t)thread_spawn, 0, 1);
    register_func("THREAD-YIELD", (func0_t)thread_yield, 0, 0);
    register_func("THREAD-WAIT", (func0_t)thread_wait, 0, 1);
    register_func("THREAD-KILL", (func0_t)thread_kill, 0, 1);
    register_func("THREAD-ID", (func0_t)current_thread_id, 0, 0);
    register_func("THREAD-STATE", (func0_t)thread_state, 0, 1);
    register_func("SEM-CREATE", (func0_t)sem_create, 0, 1);
    register_func("SEM-WAIT", (func0_t)sem_wait, 0, 1);
    register_func("SEM-SIGNAL", (func0_t)sem_signal, 0, 1);

    init_main_thread();
    init_sems();
    init_free_threads();
}
