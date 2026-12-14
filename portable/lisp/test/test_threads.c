#include <stdio.h>
#include <stddef.h>
#include <stdint.h>
#include <setjmp.h>
#include "test.h"
#include "alloc.h"
#include "objects.h"
#include "symbols.h"
#include "eval.h"
#include "../threads.h"

jmp_buf jmp_env;

// Количество используемых потоков
extern int total_threads;
// Хранилище потоков
extern thread_t threads[MAX_THREADS];
// Список свободных потоков
extern thread_t* free_threads;
// Стек завершенных (мертвых) потоков для переиспользования
extern thread_t* dead_threads;
// Активный поток (по умолчанию главный поток)
extern thread_t* current_thread;
// Хранилище семафоров
extern sem_t sems[MAX_SEMS];
// Освобождение памяти для потока
extern void free_thread(thread_t* thread);
// Очистка пула мертвых потоков
extern void free_dead_threads();

// Режим проверки штатной изоляции ошибок фоновых потоков (thread_on_error)
static int test_on_error_mode = 0;

void error(char* str, ...)
{
    if (test_on_error_mode)
        thread_on_error();
    longjmp(jmp_env, 1);
}

// Создает Lisp-вызов (THREAD-YIELD)
static object_t make_yield_expr()
{
    return new_pair(NEW_SYMBOL("THREAD-YIELD"), NULLOBJ);
}

static object_t make_progn_yield_expr(int val)
{
    object_t yield_call = make_yield_expr();
    return new_pair(NEW_SYMBOL("PROGN"),
                    new_pair(yield_call,
                             new_pair(new_number(val), NULLOBJ)));
}

// Создает Lisp-вызов (THREAD-KILL <thread_id>)
static object_t make_kill_expr(int id)
{
    return new_pair(NEW_SYMBOL("THREAD-KILL"),
                    new_pair(new_number(id), NULLOBJ));
}

// Создает Lisp-вызов (SEM-WAIT <sem_id>)
static object_t make_sem_wait_expr(int sem_id)
{
    return new_pair(NEW_SYMBOL("SEM-WAIT"),
                    new_pair(new_number(sem_id), NULLOBJ));
}

// Создает Lisp-форму (PROGN (SEM-WAIT <sem_id>) <val>):
// поток паркуется на семафоре, после пробуждения вычисляет val и завершается
static object_t make_sem_wait_expr_val(int sem_id, int val)
{
    return new_pair(NEW_SYMBOL("PROGN"),
                    new_pair(make_sem_wait_expr(sem_id),
                             new_pair(new_number(val), NULLOBJ)));
}

void reset_threads()
{
    for (int i = 0; i < MAX_THREADS; i++)
    {
        if (threads[i].protected != NULL)
        {
            free_thread(&threads[i]);
            threads[i].protected = NULL;
        }
    }
    dead_threads = NULL;
    current_thread = NULL;
    free_threads = NULL;
    total_threads = 0;
}

/**
 * Тест инициализации потоков
 * Проверка, что главный поток создан и активен
 */
void test_init_threads()
{
    init_threads();
    printf("test_init_threads: ");
    ASSERT(current_thread, threads);
    ASSERT(current_thread->free, 0);
    ASSERT(free_threads, &threads[1]);
    ASSERT(threads[MAX_THREADS - 1].next, NULL);
    ASSERT(total_threads, 1);

    ASSERT(current_thread->next, current_thread);
    ASSERT(current_thread->prev, current_thread);

    reset_threads();
}

/**
 * Тест создания FIFO очереди потоков с настоящим eval
 *
 * При thread_spawn новые потоки добавляются в конец активной очереди (FIFO).
 * Проверяется порядок потоков и связей в кольцевом списке.
 */
void test_spawn_order()
{
    init_threads();
    printf("test_spawn_threads: ");
    object_t id1 = thread_spawn(make_yield_expr());
    object_t id2 = thread_spawn(make_yield_expr());
    object_t id3 = thread_spawn(make_yield_expr());

    ASSERT(get_value(id1), 1);
    ASSERT(get_value(id2), 2);
    ASSERT(get_value(id3), 3);

    thread_t* thread1 = get_thread(id1);
    thread_t* thread2 = get_thread(id2);
    thread_t* thread3 = get_thread(id3);

    ASSERT(current_thread->next, thread1);
    ASSERT(thread1->next, thread2);
    ASSERT(thread2->next, thread3);
    ASSERT(thread3->next, current_thread);

    ASSERT(current_thread->prev, thread3);
    ASSERT(thread1->prev, current_thread);
    ASSERT(thread2->prev, thread1);
    ASSERT(thread3->prev, thread2);

    ASSERT(total_threads, 4);
    ASSERT(free_threads, &threads[4]);

    reset_threads();
}

/**
 * Тест создания потоков при нехватке памяти
 */
void test_spawn_out_of_memory()
{
    init_threads();
    printf("test_spawn_out_of_memory: ");
    object_t expr = make_yield_expr();
    for (int i = 0; i < MAX_THREADS - 1; i++)
    {
        thread_spawn(expr);
    }
    ASSERT(total_threads, MAX_THREADS);
    // Попытка создать еще один поток должна вызвать ошибку
    if (setjmp(jmp_env) == 0)
    {
        thread_spawn(expr);
        FAIL;
    }

    reset_threads();
}

/**
 * Тест переключения и вычисления (PROGN (THREAD-YIELD) <val>) через настоящий eval
 */
void test_yield_order()
{
    init_threads();
    printf("test_yield_order: ");

    // Создаем два потока с Lisp-формами (PROGN (THREAD-YIELD) 10) и (PROGN (THREAD-YIELD) 20)
    object_t id1 = thread_spawn(make_progn_yield_expr(10));
    object_t id2 = thread_spawn(make_progn_yield_expr(20));

    thread_t* t1 = get_thread(id1);
    thread_t* t2 = get_thread(id2);

    ASSERT(t1->free, 0);
    ASSERT(t2->free, 0);
    ASSERT(total_threads, 3);

    // 1-й yield главного потока: поток 1 начинает вычисление, делает THREAD-YIELD и передает управление потоку 2.
    // Поток 2 делает THREAD-YIELD и возвращает управление главному потоку.
    thread_yield();

    ASSERT(t1->free, 0);
    ASSERT(t2->free, 0);

    // 2-й yield главного потока: поток 1 продолжает вычисление PROGN, вычисляет 10 и завершается (ret).
    // Поток 2 продолжает вычисление PROGN, вычисляет 20 и завершается (ret).
    // Управление возвращается главному потоку.
    thread_yield();

    ASSERT(t1->free, 1);
    ASSERT(t2->free, 1);
    ASSERT(get_value(t1->result), 10);
    ASSERT(get_value(t2->result), 20);
    ASSERT(total_threads, 1);
    ASSERT(current_thread, threads);

    reset_threads();
}

/**
 * Тест принудительного уничтожения фонового потока с помощью thread_kill
 */
void test_thread_kill()
{
    init_threads();
    printf("test_thread_kill: ");
    object_t id1 = thread_spawn(make_yield_expr());
    object_t id2 = thread_spawn(make_yield_expr());

    thread_t* thread1 = get_thread(id1);
    thread_t* thread2 = get_thread(id2);

    thread_kill(id1);
    ASSERT(total_threads, 2);
    ASSERT(thread1->free, 1);
    ASSERT(dead_threads, thread1);

    ASSERT(current_thread->next, thread2);
    ASSERT(thread2->prev, current_thread);
    ASSERT(thread2->next, current_thread);
    ASSERT(current_thread->prev, thread2);

    // Вновь создаем поток и проверяем, что он переиспользует слот из dead_threads
    object_t id1_again = thread_spawn(make_yield_expr());
    ASSERT(get_value(id1_again), 1);
    ASSERT(get_thread(id1_again)->free, 0);
    ASSERT(dead_threads, NULL);

    // Попытка убить главный поток должна вызвать ошибку
    if (setjmp(jmp_env) == 0)
    {
        thread_kill(new_number(0));
        FAIL;
    }

    reset_threads();
}

/**
 * Тест самоуничтожения текущего потока через вычисление Lisp-формы (THREAD-KILL 2)
 */
void test_thread_kill_current()
{
    init_threads();
    printf("test_thread_kill_current: ");
    object_t id1 = thread_spawn(make_yield_expr());
    // Поток 2 исполняет (THREAD-KILL 2) через настоящий eval
    object_t id2 = thread_spawn(make_kill_expr(2));

    // Передаем управление в очередь: поток 1 делает (THREAD-YIELD) и переключается на поток 2.
    // Поток 2 выполняет самоуничтожение (THREAD-KILL 2) и переключается обратно на главный поток.
    thread_yield();

    ASSERT(get_thread(id2)->free, 1);
    ASSERT(total_threads, 2);

    thread_t* thread1 = get_thread(id1);
    ASSERT(current_thread->next, thread1);
    ASSERT(thread1->next, current_thread);

    reset_threads();
}

/**
 * Тест вычисления выражения через настоящий eval, возврата по ret и перехвата результата в kill_current_thread
 */
void test_eval_and_finish()
{
    init_threads();
    printf("test_eval_and_finish: ");
    // Передаем число 42 как выражение для настоящего eval
    object_t id = thread_spawn(new_number(42));
    thread_t* thread = get_thread(id);

    // До передачи управления созданный поток находится в очереди
    ASSERT(thread->free, 0);
    ASSERT(total_threads, 2);

    // Главный поток уступает управление: созданный поток вычисляет 42,
    // завершается через ret в kill_current_thread и сохраняет результат.
    thread_yield();

    ASSERT(thread->free, 1);
    ASSERT(get_value(thread->result), 42);
    ASSERT(total_threads, 1);

    reset_threads();
}

/**
 * Тест очистки мертвых потоков при thread_yield и переиспользования одного потока в thread_spawn
 */
void test_dead_threads_cleanup_and_reuse()
{
    init_threads();
    printf("test_dead_threads_cleanup_and_reuse: ");

    object_t id = thread_spawn(new_number(42));
    thread_t *thread = get_thread(id);

    // Запускаем поток и ждем его завершения
    thread_yield();

    // При выходе из thread_yield завершившийся поток физически очищен и возвращен в free_threads
    ASSERT(thread->free, 1);
    ASSERT(dead_threads, NULL);
    ASSERT(free_threads, thread);
    ASSERT(thread->stack, NULL);

    // Проверяем частичное переиспользование: убиваем два потока без yield
    object_t id1 = thread_spawn(make_yield_expr());
    object_t id2 = thread_spawn(make_yield_expr());
    thread_t *t1 = get_thread(id1);
    thread_t *t2 = get_thread(id2);
    void *saved_stack2 = t2->stack;

    thread_kill(id1);
    thread_kill(id2);
    // В dead_threads находятся t2 -> t1
    ASSERT(dead_threads, t2);
    ASSERT(t2->next, t1);

    // thread_spawn должен забрать t2 (с сохранением стека) и очистить t1 в free_threads
    object_t new_id = thread_spawn(make_yield_expr());
    thread_t *reused = get_thread(new_id);
    ASSERT(reused, t2);
    ASSERT(reused->stack, saved_stack2);
    ASSERT(t1->stack, NULL);
    ASSERT(free_threads, t1);
    ASSERT(dead_threads, NULL);

    reset_threads();
}

/**
 * Тест пропуска остановленного потока планировщиком.
 * Поток A ставится на паузу: thread_yield передает управление только потоку B.
 * После thread_resume поток A дорабатывает до конца.
 */
void test_pause_skips_thread()
{
    init_threads();
    printf("test_pause_skips_thread: ");
    object_t id1 = thread_spawn(make_progn_yield_expr(10));
    object_t id2 = thread_spawn(make_progn_yield_expr(20));

    thread_t* t1 = get_thread(id1);
    thread_t* t2 = get_thread(id2);

    // Останавливаем поток A - планировщик должен его пропускать
    thread_pause(id1);
    ASSERT(t1->state, PAUSED);
    ASSERT(t2->state, RUNNING);

    // Две уступки: поток B успевает начаться и завершиться,
    // остановленный поток A управления не получает
    thread_yield();
    thread_yield();

    ASSERT(t2->free, 1);
    ASSERT(get_value(t2->result), 20);
    ASSERT(t1->free, 0);
    ASSERT(t1->result, 0);
    ASSERT(total_threads, 2);

    // Возобновляем поток A - он дорабатывает и завершается
    thread_resume(id1);
    ASSERT(t1->state, RUNNING);
    thread_yield();
    thread_yield();

    ASSERT(t1->free, 1);
    ASSERT(get_value(t1->result), 10);
    ASSERT(total_threads, 1);
    ASSERT(current_thread, threads);

    reset_threads();
}

/**
 * Тест мгновенного возврата thread_yield, когда все остальные потоки остановлены:
 * главный поток продолжает работу, кольцо активных потоков не меняется
 */
void test_yield_all_paused_continues()
{
    init_threads();
    printf("test_yield_all_paused_continues: ");
    object_t id1 = thread_spawn(make_yield_expr());
    object_t id2 = thread_spawn(make_yield_expr());
    thread_t* t1 = get_thread(id1);
    thread_t* t2 = get_thread(id2);

    thread_pause(id1);
    thread_pause(id2);

    thread_yield();
    thread_yield();

    ASSERT(t1->free, 0);
    ASSERT(t2->free, 0);
    ASSERT(t1->result, 0);
    ASSERT(t2->result, 0);
    ASSERT(total_threads, 3);
    ASSERT(current_thread, threads);
    // Остановленные потоки остаются в кольце
    ASSERT(current_thread->next, t1);
    ASSERT(current_thread->prev, t2);

    reset_threads();
}

/**
 * Тест ошибки тупика при самоостановке: если других готовых потоков нет,
 * thread_pause для текущего потока не может оставить управление на нем
 * и возбуждает ошибку, сохраняя состояние RUNNING и целостность кольца.
 */
void test_pause_current_no_ready_error()
{
    init_threads();
    printf("test_pause_current_no_ready_error: ");
    object_t id1 = thread_spawn(make_yield_expr());
    thread_t* t1 = get_thread(id1);
    thread_pause(id1); // фоновый поток остановлен

    // Главный поток пытается остановить сам себя, когда готовых потоков нет
    int caught = 0;
    if (setjmp(jmp_env) == 0)
    {
        thread_pause(new_number(0));
        FAIL;
    }
    else
    {
        caught = 1;
    }

    ASSERT(caught, 1);
    ASSERT(t1->free, 0);
    ASSERT(current_thread, threads);
    ASSERT(total_threads, 2);
    // Состояние главного потока должно остаться RUNNING (до ошибки не менялось)
    ASSERT(threads[0].state, RUNNING);

    // Защитная проверка в thread_yield: если текущий поток в состоянии PAUSED
    // и других готовых потоков нет, thread_yield также возбуждает ошибку
    threads[0].state = PAUSED;
    caught = 0;
    if (setjmp(jmp_env) == 0)
    {
        thread_yield();
        FAIL;
    }
    else
    {
        caught = 1;
    }
    ASSERT(caught, 1);

    reset_threads();
}

/**
 * Тест немедленного переключения при парковке на семафоре:
 * SEM-WAIT без разрешений сразу передает управление главному потоку
 * (тот же путь самоостановки), а sem_signal будит поток напрямую -
 * он вычисляет значение после SEM-WAIT и завершается.
 */
void test_sem_wait_parks()
{
    init_threads();
    printf("test_sem_wait_parks: ");
    object_t sem = sem_create(new_number(0));
    int sid = get_value(sem);

    // Форма (PROGN (SEM-WAIT s) 77) — без THREAD-YIELD!
    object_t id1 = thread_spawn(make_sem_wait_expr_val(sid, 77));
    thread_t* t1 = get_thread(id1);

    // Главный поток уступает управление: t1 встает на семафор
    // и немедленно возвращает управление в главный поток, не доходя до 77
    thread_yield();

    ASSERT(current_thread, threads);
    ASSERT(t1->state, PAUSED);
    ASSERT(t1->free, 0);
    ASSERT(t1->result, 0);
    ASSERT(t1->waiting_on, &sems[sid]);
    ASSERT(sems[sid].head, t1);
    ASSERT(sems[sid].count, 0);

    // Сигнал будит t1 напрямую (счетчик не трогается), yield дает ему
    // доработать: он вычисляет 77 и завершается
    sem_signal(sem);
    ASSERT(t1->state, RUNNING);
    ASSERT(t1->waiting_on, NULL);
    ASSERT(sems[sid].head, NULL);
    thread_yield();

    ASSERT(t1->free, 1);
    ASSERT(get_value(t1->result), 77);
    // прямой пробуждающий сигнал: разрешение передано без счетчика
    ASSERT(sems[sid].count, 0);
    ASSERT(total_threads, 1);
    ASSERT(current_thread, threads);

    reset_threads();
}

/**
 * Тест тупика при самоуничтожении: главный поток паркуется на семафоре
 * (управление уходит фоновому потоку), а фоновый поток завершает себя
 * через THREAD-KILL. Готовых потоков для переключения нет -
 * thread_kill вызывает ошибку.
 */
void test_kill_current_no_ready()
{
    init_threads();
    printf("test_kill_current_no_ready: ");
    object_t sem = sem_create(new_number(0));

    // Поток 1 исполняет (THREAD-KILL 1) - убивает себя, когда готовых нет
    object_t id1 = thread_spawn(make_kill_expr(1));
    thread_t* t1 = get_thread(id1);
    ASSERT(t1->state, RUNNING);
    ASSERT(total_threads, 2);

    // Главный поток сам встает на семафор: парковка уводит управление
    // потоку 1, тот убивает себя при отсутствии готовых -> ошибка
    if (setjmp(jmp_env) == 0)
    {
        sem_wait(sem);
        FAIL;
    }

    reset_threads();
}

/**
 * Тест сброса состояния при переиспользовании слота завершенного потока:
 * остановленный и убитый поток попадает в dead_threads, новый поток
 * в том же слоте должен стартовать в состоянии RUNNING
 */
void test_spawn_resets_state()
{
    init_threads();
    printf("test_spawn_resets_state: ");
    object_t id = thread_spawn(new_number(42));
    thread_t* thread = get_thread(id);

    thread_pause(id);
    ASSERT(thread->state, PAUSED);

    thread_kill(id); // неактивный поток - без переключения контекста
    ASSERT(dead_threads, thread);

    // Новый поток переиспользует слот и должен стартовать готовым к выполнению
    object_t new_id = thread_spawn(new_number(43));
    ASSERT(get_value(new_id), get_value(id));
    ASSERT(thread->state, RUNNING);

    thread_yield();
    ASSERT(thread->free, 1);
    ASSERT(get_value(thread->result), 43);
    ASSERT(total_threads, 1);

    reset_threads();
}

/**
 * Тест изоляции неперехваченных ошибок в фоновых потоках (thread_on_error):
 * 1) Падение фонового потока завершает только его, без longjmp на чужой стек
 *    и без повреждения соседних потоков и current_thread.
 * 2) При тупике в фоновом потоке (главный поток был остановлен) thread_on_error
 *    принудительно возобновляет главный поток и безопасно возвращает управление.
 */
void test_background_thread_error_isolation()
{
    init_threads();
    printf("test_background_thread_error_isolation: ");
    test_on_error_mode = 1;

    // Поток 1 вызывает неизвестную функцию (UNKNOWN-FUNC) -> генерирует error()
    object_t bad_expr = new_pair(NEW_SYMBOL("UNKNOWN-FUNC"), NULLOBJ);
    object_t id1 = thread_spawn(bad_expr);
    // Поток 2 штатно вычисляет число 99
    object_t id2 = thread_spawn(new_number(99));

    thread_t* t1 = get_thread(id1);
    thread_t* t2 = get_thread(id2);

    // Если бы сработал longjmp(jmp_env, 1), мы бы попали в ветку FAIL
    if (setjmp(jmp_env) == 0)
    {
        thread_yield();
    }
    else
    {
        test_on_error_mode = 0;
        FAIL;
    }

    ASSERT(t1->free, 1);
    ASSERT(t2->free, 1);
    ASSERT(get_value(t2->result), 99);
    ASSERT(current_thread, threads);
    ASSERT(total_threads, 1);

    // Сценарий тупика: главный поток паркуется на семафоре (управление
    // уходит фоновому потоку), фоновый поток ошибается - thread_on_error
    // принудительно возобновляет главный (отцепив его от очереди семафора)
    // и убивает только упавший поток
    object_t sem = sem_create(new_number(0));
    int sid = get_value(sem);
    object_t id3 = thread_spawn(new_pair(NEW_SYMBOL("UNKNOWN-FUNC"), NULLOBJ));
    thread_t* t3 = get_thread(id3);
    if (setjmp(jmp_env) == 0)
    {
        sem_wait(sem); // парковка главного -> управление уходит потоку 3
    }
    else
    {
        test_on_error_mode = 0;
        FAIL;
    }

    ASSERT(t3->free, 1);
    ASSERT(current_thread, threads);
    ASSERT(threads[0].state, RUNNING);
    ASSERT(threads[0].waiting_on, NULL);
    ASSERT(sems[sid].head, NULL);
    ASSERT(total_threads, 1);

    test_on_error_mode = 0;
    reset_threads();
}

/**
 * Тест примитива THREAD-STATE: возвращает RUNNING для готового потока,
 * PAUSED для остановленного и FREE для завершенного (свободного слота).
 * Интернированные символы позволяют сравнивать результат по указателю.
 */
void test_thread_state()
{
    init_threads();
    printf("test_thread_state: ");
    object_t id1 = thread_spawn(make_yield_expr());

    // Новый поток готов к выполнению
    ASSERT(thread_state(id1), NEW_SYMBOL("RUNNING"));

    // Остановленный поток
    thread_pause(id1);
    ASSERT(thread_state(id1), NEW_SYMBOL("PAUSED"));

    // Возобновленный поток
    thread_resume(id1);
    ASSERT(thread_state(id1), NEW_SYMBOL("RUNNING"));

    // Убитый поток - слот свободен
    thread_kill(id1);
    ASSERT(thread_state(id1), NEW_SYMBOL("FREE"));

    // Главный поток всегда готов
    ASSERT(thread_state(new_number(0)), NEW_SYMBOL("RUNNING"));

    reset_threads();
}

/**
 * Тест создания семафоров: последовательные идентификаторы из пула,
 * отрицательный счетчик, нечисловой аргумент и исчерпание слотов
 * вызывают ошибку
 */
void test_sem_create()
{
    init_threads();
    printf("test_sem_create: ");

    object_t s0 = sem_create(new_number(0));
    object_t s1 = sem_create(new_number(5));
    ASSERT(get_value(s0), 0);
    ASSERT(get_value(s1), 1);
    ASSERT(sems[0].free, 0);
    ASSERT(sems[1].count, 5);
    ASSERT(sems[1].head, NULL);
    ASSERT(sems[1].tail, NULL);

    // Отрицательный счетчик - ошибка
    int caught = 0;
    if (setjmp(jmp_env) == 0)
        sem_create(new_number(-1));
    else
        caught = 1;
    ASSERT(caught, 1);

    // Не числовой аргумент - ошибка
    caught = 0;
    if (setjmp(jmp_env) == 0)
        sem_create(NEW_SYMBOL("X"));
    else
        caught = 1;
    ASSERT(caught, 1);

    // Исчерпание пула семафоров - ошибка
    for (int i = 2; i < MAX_SEMS; i++)
        sem_create(new_number(0));
    caught = 0;
    if (setjmp(jmp_env) == 0)
        sem_create(new_number(0));
    else
        caught = 1;
    ASSERT(caught, 1);

    // Идентификатор вне диапазона - ошибка
    caught = 0;
    if (setjmp(jmp_env) == 0)
        sem_wait(new_number(MAX_SEMS));
    else
        caught = 1;
    ASSERT(caught, 1);

    reset_threads();
}

/**
 * Тест немедленного захвата и накопления: sem_wait при наличии
 * разрешений не блокирует, sem_signal без ждущих копит счетчик
 */
void test_sem_count_immediate()
{
    init_threads();
    printf("test_sem_count_immediate: ");
    object_t sem = sem_create(new_number(2));
    int sid = get_value(sem);

    // Два захвата без блокировки (главный - единственный поток)
    sem_wait(sem);
    sem_wait(sem);
    ASSERT(sems[sid].count, 0);
    ASSERT(sems[sid].head, NULL);

    // Сигналы без ждущих копируют разрешения в счетчик
    sem_signal(sem);
    sem_signal(sem);
    sem_signal(sem);
    ASSERT(sems[sid].count, 3);

    reset_threads();
}

/**
 * Тест порядка пробуждения (FIFO): два ждущих потока получают
 * разрешения строго в порядке постановки в очередь
 */
void test_sem_fifo()
{
    init_threads();
    printf("test_sem_fifo: ");
    object_t sem = sem_create(new_number(0));
    int sid = get_value(sem);

    object_t id1 = thread_spawn(make_sem_wait_expr_val(sid, 10));
    object_t id2 = thread_spawn(make_sem_wait_expr_val(sid, 20));
    thread_t* t1 = get_thread(id1);
    thread_t* t2 = get_thread(id2);

    // Первая уступка: оба потока паркуются на семафоре (t1 первым,
    // t2 вторым - в порядке очереди), управление возвращается main
    thread_yield();
    ASSERT(sems[sid].head, t1);
    ASSERT(sems[sid].tail, t2);
    ASSERT(t1->wait_next, t2);
    ASSERT(t2->wait_prev, t1);

    // Первый сигнал будит только t1: он дорабатывает, t2 еще ждет
    sem_signal(sem);
    thread_yield();
    ASSERT(t1->free, 1);
    ASSERT(get_value(t1->result), 10);
    ASSERT(t2->state, PAUSED);
    ASSERT(t2->free, 0);
    ASSERT(sems[sid].head, t2);

    // Второй сигнал будит t2: очередь пустеет
    sem_signal(sem);
    thread_yield();
    ASSERT(t2->free, 1);
    ASSERT(get_value(t2->result), 20);
    ASSERT(sems[sid].head, NULL);
    ASSERT(sems[sid].count, 0);
    ASSERT(total_threads, 1);

    reset_threads();
}

/**
 * Тест отцепления мертвого ждущего: завершение потока убирает его
 * из очереди семафора, поэтому сигнал не пытается будить свободный
 * слот, а копит разрешение в счетчике
 */
void test_sem_kill_unlinks_waiter()
{
    init_threads();
    printf("test_sem_kill_unlinks_waiter: ");
    object_t sem = sem_create(new_number(0));
    int sid = get_value(sem);

    object_t id1 = thread_spawn(make_sem_wait_expr(sid));
    thread_t* t1 = get_thread(id1);
    thread_yield(); // поток паркуется на семафоре
    ASSERT(sems[sid].head, t1);

    thread_kill(id1);
    ASSERT(t1->free, 1);
    ASSERT(t1->waiting_on, NULL);
    ASSERT(sems[sid].head, NULL);
    ASSERT(sems[sid].tail, NULL);

    // Сигнал не падает на мертвом идентификаторе: разрешение копится
    sem_signal(sem);
    ASSERT(sems[sid].count, 1);

    // Накопленное разрешение захватывается немедленно
    sem_wait(sem);
    ASSERT(sems[sid].count, 0);

    reset_threads();
}

/**
 * Тест ошибки тупика: sem_wait на пустом семафоре при отсутствии
 * других готовых потоков завершается ошибкой ДО постановки в очередь -
 * очередь семафора не повреждается
 */
void test_sem_deadlock_error()
{
    init_threads();
    printf("test_sem_deadlock_error: ");
    object_t sem = sem_create(new_number(0));
    int sid = get_value(sem);

    int caught = 0;
    if (setjmp(jmp_env) == 0)
        sem_wait(sem);
    else
        caught = 1;
    ASSERT(caught, 1);

    // Предпроверка тупика: главный не попал в очередь семафора
    ASSERT(threads[0].waiting_on, NULL);
    ASSERT(sems[sid].head, NULL);
    ASSERT(threads[0].state, RUNNING);

    reset_threads();
}

/**
 * Тест чистоты переиспользуемого слота: поток, убитый во время
 * ожидания семафора, не оставляет новому потоку своего состояния
 */
void test_sem_spawn_clean_slot()
{
    init_threads();
    printf("test_sem_spawn_clean_slot: ");
    object_t sem = sem_create(new_number(0));
    int sid = get_value(sem);

    object_t id = thread_spawn(make_sem_wait_expr(sid));
    thread_t* thread = get_thread(id);
    thread_yield();   // поток паркуется
    thread_kill(id);  // убит во время ожидания - отцеплен от очереди
    ASSERT(thread->waiting_on, NULL);

    // Новый поток в том же слоте стартует чистым
    object_t new_id = thread_spawn(new_number(43));
    ASSERT(get_value(new_id), get_value(id));
    ASSERT(thread->waiting_on, NULL);
    ASSERT(thread->wait_prev, NULL);
    ASSERT(thread->wait_next, NULL);

    thread_yield();
    ASSERT(thread->free, 1);
    ASSERT(get_value(thread->result), 43);

    reset_threads();
}

int main()
{
    printf("--------------test threads (with real eval)---------------------\n");
    init_regions();
    init_objects();
    init_eval();

    test_init_threads();
    test_spawn_order();
    test_spawn_out_of_memory();
    test_yield_order();
    test_thread_kill();
    test_thread_kill_current();
    test_eval_and_finish();
    test_dead_threads_cleanup_and_reuse();
    test_pause_skips_thread();
    test_yield_all_paused_continues();
    test_pause_current_no_ready_error();
    test_sem_wait_parks();
    test_kill_current_no_ready();
    test_spawn_resets_state();
    test_background_thread_error_isolation();
    test_thread_state();
    test_sem_create();
    test_sem_count_immediate();
    test_sem_fifo();
    test_sem_kill_unlinks_waiter();
    test_sem_deadlock_error();
    test_sem_spawn_clean_slot();
    return 0;
}
