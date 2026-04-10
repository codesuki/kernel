#include "task.h"
#include "interrupt.h"
#include "lib.h"
#include "memory.h"
#include "pci.h"
#include "print.h"
#include "time.h"

task* task_first = nullptr;
task* task_current = nullptr;
// My guess is that we probably want to 'lose' the initial kernel loader task.
// Which means we create a new stack and switch to a new task that we define
// here. What happens with the initial kernel stack? Can we clean it up somehow?
// It won't be needed anymore because we jump out of kmain.
task* task_scheduler = nullptr;
task* task_idle = nullptr;
task* service_mouse = nullptr;
task* service_keyboard = nullptr;
task* service_network = nullptr;
task* service_dhcp = nullptr;
task* service_dns = nullptr;

void task_mark_finished(task* task) {
  task->state = finished;
  printf("task_mark_finished: switching to scheduler\n");
  switch_task(task, task_scheduler);
}

void trampoline() {
  printf("finished a task\n");
  task_mark_finished(task_current);
  // Before we called hlt here which wastes time, but it also resulted in a
  // crash because after a hardware interrupt we would jump behind the hlt.
  switch_task(task_current, task_scheduler);
}

// TODO: added task prefix for namespacing. Check C best practices.
void task_setup_stack(u64 rsp) {
  // TODO: we could null it, but maybe that's too much work, also, how big is it
  // even?
  // Make space for the pointer by subtracting it. The stack grows down.
  u64* s = (u64*)(rsp - sizeof(u64*));
  s[0] = (u64)&trampoline;
  printf("task_setup_stack: trampoline=%x\n", s);
}

// TODO: actually we want to allocate a new stack/task now..
void task_new(u64 entry_point, u64 stack_bottom, u32 stack_size, task* task) {
  printf("New task %x\n", entry_point);
  // memset to 0
  task->state = running;
  task->queue.head = malloc(sizeof(task->queue.head));
  *task->queue.head = nullptr;
  task->rip = entry_point;

  // Set rsp to end of stack memory because it grows down.
  // E.g. Stack is from 0x200000 to 0x400000. We set it to 0x400000.
  u64 rsp = stack_bottom + stack_size;
  task->rsp = rsp;
  // Stack setup was here, but it's separate now because user and kernel stack
  // is different.

  // enable interrupt bit
  // before we restored eflags using popfd, but we switched to using iretq which
  // loads eflags from the stack, hence the sti at the end of switch_task has no
  // effect.
  task->rflags = 1 << 9;

  if (task_first == nullptr) {
    // First task
    task_first = task;
    task_first->next = task_first;
  } else {
    // Add to end of list
    struct task* t = task_first;
    for (; t->next != task_first; t = t->next) {
    }
    t->next = task;
    task->next = task_first;
  }
}

#define STACK_SIZE 8192

extern pml4_entry* kernel_pml4;

task* task_new_kernel(u64 entry_point) {
  task* task = (struct task*)malloc(sizeof(*task));

  // There is a bug here. Stack needs to be aligned. We just take whatever we
  // get from malloc.
  u64 stack = (u64)malloc(STACK_SIZE);
  task_setup_stack(stack + STACK_SIZE);
  task_new(entry_point, stack, STACK_SIZE, task);

  // We push the trampoline pointer on the stack so we need to update rsp.
  task->rsp -= sizeof(u64*);

  printf("task_new_kernel: rsp=%x\n", task->rsp);

  // Configure page table
  task->cr3 = (u64)kernel_pml4;
  // Point to user segments
  // We have to set RPL = 3
  // ref: Vol 3 3.4.2 Segment Selectors
  task->ss = 0x10;
  task->cs = 0x8;
  return task;
}

extern u64 ac97_buffer_start;
extern ac97_status* ac97_shared_status;

task* task_new_user(pml4_entry* pml4, u64 entry_point) {
  printf("task_new_user: entry_point=%x\n", entry_point);
  // needs a stack in user land
  // allocate physical memory
  memory* m = memory_remove();
  // TODO: Do stack setup here.
  const u64 stack_end = 0x00007fffffffffff - m->size + 1;
  // map it to the heap
  printf("task_new_user: user stack: virt=%x phys_start=%x phys_end=%x\n",
	 stack_end, m->address, m->address + m->size);
  pages_map_contiguous(pml4, stack_end, m->address, m->address + m->size);

  m = memory_remove();
  // TODO: Do stack setup here.
  // Could just have 'new stack' in kernel and some other place that tracks it.
  const u64 kernel_stack_end = (u64)physical2virtual((void*)m->address);
  // map it to the heap
  printf("task_new_user: kernel stack: virt=%x phys_start=%x phys_end=%x\n",
	 kernel_stack_end, m->address, m->address + m->size);
  pages_map_contiguous(kernel_pml4, kernel_stack_end, m->address,
		       m->address + m->size);

  // map access to sound to a well known address.
  // what could that address be? far away from stack and heap?
  // Maybe below 6mb given we start user code at 6?
  const u64 sound_address = 0x200000;  // at 2mb
  const u64 page_size = 0x200000;
  const u64 sound_address_physical = (u64)virtual2physical(ac97_shared_status);
  pages_map_contiguous(pml4, sound_address, sound_address_physical,
		       sound_address_physical + page_size);

  const u64 sound_buffers_address = 0x400000;  // at 4mb
  pages_map_contiguous(pml4, sound_buffers_address, ac97_buffer_start,
		       ac97_buffer_start + page_size);

  task* task = (struct task*)malloc(sizeof(*task));

  // Problem: the stack that we allocate above has a physical address. To
  // 'prepare it', e.g. put the trampoline there or similar we need the virtual
  // address, but in the kernel paging table. Here though we need to pass the
  // virtual address in the user paging table. We are already doing this part.
  task_new(entry_point, stack_end, m->size, task);

  // Configure page table
  task->cr3 = (u64)pml4;
  // Point to user segments
  // We have to set RPL = 3
  // ref: Vol 3 3.4.2 Segment Selectors
  //
  // Pull this info from somewhere. Too magic.
  task->ss = 0x18 | 3;
  task->cs = 0x20 | 3;

  task->kernel_rsp = kernel_stack_end + m->size;

  return task;
}

u64 user_heap_end = 0x00007fffffffffff + 1 - 0x100000000;

// TODO: does this work for more than 2 tasks? Doesn't look like it.
void task_grow_heap() {
  for (int i = 0; i < 5; i++) {
    memory* m = memory_remove();
    pages_map_contiguous((pml4_entry*)task_current->cr3, user_heap_end,
			 m->address, m->address + m->size);
    user_heap_end += m->size;
  }
}

// TODO: free memory
task* task_remove(task* task) {
  printf("Removing task\n");

  free(task->queue.head);

  // Case 1: It's the first task
  // Assumption: Never happens because it's the scheduler.
  if (task_first == task) {
    task_first = task->next;
    return task_first;
  }

  // Case 2: It's in the middle or the last task. Behavior is the same.
  struct task* t = task_first;
  for (; t->next != task_first; t = t->next) {
    if (t->next == task) {
      t->next = task->next;
      return t;
    }
  }
  //
  // return ?
}

task* task_move_last(task* t) {
  printf("Moving task to the end\n");

  // what to do?
  // unlink the current task from prev/nextk

  task* prev = nullptr;
  task* current = task_first;
  while (current != t) {
    prev = current;
    current = current->next;
  }

  if (prev != nullptr) {
    prev->next = current->next;
  } else {
    task_first = current->next;
  }

  current = task_first;
  while (current->next != nullptr) {
    current = current->next;
  }

  current->next = t;
  t->next = nullptr;

  return t;
}

void sleep(u64 ms) {
  // how do I find the task that this should apply
  // let's assume it's current
  task_current->state = blocked;
  task_current->sleep_until = get_global_timer_value() + ms * _1ms;
  // We want to reschedule after the sleep because the current task becomes
  // blocking.
  // reschedule()
  // let's call hlt for now
  // printf("sleep: sleeping for %dms\n", ms);
  switch_task(task_current, task_scheduler);
}

void print_task(task* task) {
  printf(
      "task: rsp = %x, eip = %x\nrax = %x, rcx = %x, rdx = %x\nrsi = %x, rdi = "
      "%x, r8 = %x\nr9 = %x, r10 = %x, r11 = %x\n",
      task->rsp, task->rip, task->rax, task->rcx, task->rdx, task->rsi,
      task->rdi, task->r8, task->r9, task->r10, task->r11);
}

void print_regs(interrupt_registers* regs) {
  printf(
      "regs:  rsp = %x, eip = %x\nrax = %x, rcx = %x, rdx = %x\nrsi = %x, rdi "
      "= %x, r8 = %x\nr9 = %x, r10 = %x, r11 = %x\n",
      regs->rsp, regs->eip, regs->rax, regs->rcx, regs->rdx, regs->rsi,
      regs->rdi, regs->r8, regs->r9, regs->r10, regs->r11);
}

void task_update_context(task* task, interrupt_registers* regs) {
  // printf("task before\n");
  // print_task(task);
  // If the layout were the same we could memcpy.
  task->rsp = regs->rsp;
  task->rip = regs->eip;
  task->rax = regs->rax;
  task->rbx = regs->rbx;
  task->rcx = regs->rcx;
  task->rdx = regs->rdx;
  task->rsi = regs->rsi;
  task->rdi = regs->rdi;
  task->rbp = regs->rbp;
  task->r8 = regs->r8;
  task->r9 = regs->r9;
  task->r10 = regs->r10;
  task->r11 = regs->r11;
  task->r12 = regs->r12;
  task->r13 = regs->r13;
  task->r14 = regs->r14;
  task->r15 = regs->r15;
  task->rflags = regs->rflags;
  task->cs = regs->cs;
  task->ss = regs->ss;

  memcpy(regs->sse, task->sse_regs, 512);

  // printf("task after\n");
  // print_task(task);
}

// I guess this should be normalized and just one function, from -> to.
void update_regs_from_task(task* task, interrupt_registers* regs) {
  // printf("regs before\n");
  // print_regs(regs);
  //  If the layout were the same we could memcpy.
  regs->rsp = task->rsp;
  regs->eip = task->rip;
  regs->rax = task->rax;
  regs->rbx = task->rbx;
  regs->rcx = task->rcx;
  regs->rdx = task->rdx;
  regs->rsi = task->rsi;
  regs->rdi = task->rdi;
  regs->rbp = task->rbp;
  regs->r8 = task->r8;
  regs->r9 = task->r9;
  regs->r10 = task->r10;
  regs->r11 = task->r11;
  regs->r12 = task->r12;
  regs->r13 = task->r13;
  regs->r14 = task->r14;
  regs->r15 = task->r15;
  regs->rflags = task->rflags;
  regs->cs = task->cs;
  regs->ss = task->ss;

  memcpy(task->sse_regs, regs->sse, 512);
  // printf("regs after\n");
  // print_regs(regs);
}

void idle_task() {
  while (1) {
    // printf("idle_task: going to idle\n");
    __asm__ volatile("hlt");
    // printf("idle_task: woke up\n");
  }
}

// Task end
