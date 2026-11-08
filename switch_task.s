bits 64

global enable_syscalls
enable_syscalls:
	; write to model specific register for sysret
	mov eax, 0
	mov edx, 8 | 16 << 16
	mov ecx, 0xc0000081	; IA32_STAR
	wrmsr

	; TODO: just put syscall_wrapper here instaed of edi
	mov eax, edi
	shr rdi, 32
	mov edx, edi
	mov ecx, 0xc0000082	; IA32_LSTAR
	wrmsr

	; write rflags mask to disable interrupts on syscall
	mov edx, 0
	mov eax, 1 << 9
	mov ecx, 0xc0000084	; IA32_FMASK
	wrmsr

	ret

extern syscall_handler
extern task_current
global syscall_wrapper
syscall_wrapper:
	; ; switch stack
	; ; save user rsp
	; mov rax, rsp
	; ; switch to kernel rsp
	; mov r15, [task_current]
	; mov rsp, [r15 + 21 * 8]

	; save user rsp to kernel stack
	; push rax

;	push rcx		; contains rip
;	push r11		; contains eflags

	; Bug: I am using rax to transport the return value of the syscalls to
	; user space and when I enabled sse in commit
	; 74ade992956dc I accidentally clobbered it.
	;push rax
	push rbx
	push rcx
	push rdx
	push rsi
	push rdi
	push rbp
	push r8
	push r9
	push r10
	push r11
	push r12
	push r13
	push r14
	push r15

	push r9
	pop rcx

	call syscall_handler

	;; sysret restores rip and rflags from these registers
;	pop r11
;	pop rcx

	pop r15
	pop r14
	pop r13
	pop r12
	pop r11
	pop r10
	pop r9
	pop r8
	pop rbp
	pop rdi
	pop rsi
	pop rdx
	pop rcx
	pop rbx
	; Used for return values. See bug description above.
	; pop rax

	; ; switch stack
	; ; get user rsp
	; pop r9
	; ; save kernel rsp
	; mov r15, [task_current]
	; mov [r15 + 21 * 8], rsp
	; ; restore user rsp
	; mov rsp, r9

	; rax should have return value
	o64 sysret

global switch_task
switch_task:
	cli
	; Thought on tasks having their own memory. Does this mean I need to
	; reserve memory and copy all the code there? This would explain why
	; threading works the way it does in Linux. It probably copies the whole
	; binary there again.
	; What I have seems more like go routines.

	; TODO There's a bug. When we fill registers from
	; maybe rdi it fills in weird data.

	; Save task

	; We leave caller saved scratch registers on the stack.
	; We return after the call to switch_task
	fxsave [rdi+8*22]

	mov qword [rdi+8*2], rax
	mov qword [rdi+8*3], rbx
	mov qword [rdi+8*4], rcx
	mov qword [rdi+8*5], rdx
	mov qword [rdi+8*6], rsi
	mov qword [rdi+8*7], rdi
	mov qword [rdi+8*8], rbp
	mov qword [rdi+8*9], r8
	mov qword [rdi+8*10], r9
	mov qword [rdi+8*11], r10
	mov qword [rdi+8*12], r11
	mov qword [rdi+8*13], r12
	mov qword [rdi+8*14], r13
	mov qword [rdi+8*15], r14
	mov qword [rdi+8*16], r15

	; rax is already saved above so we can use it.
	mov qword rax, cr3
	mov qword [rdi+8*18], rax
	mov [rdi+8*19], cs
	mov [rdi+8*20], ss

	; save the flags register by pushing it to the stack, copying and
	; popping it off.
	pushfq
	; rax is already saved above so we can use it.
	pop rax
	mov qword [rdi+8*17], rax

	; rip is on stack for return
	; What does it point to?
	; The instruction after switch_task
	pop rdx
	mov qword [rdi+8*1], rdx	; 2 rip
	; move stack pointer now that stack is 'empty'
	; TODO: I think this can be moved up
	mov qword [rdi+8*0], rsp	; 1 stack ptr

	; Restore task

	fxrstor [rsi+8*22]
	; We get a pointer to a task_t. It has the saved registers.
	; Skip rax and rbx because we use it below. Restore last.
	; mov qword rax, [rsi+8*2]
	; mov qword rbx, [rsi+8*3]
	mov qword rcx, [rsi+8*4]
	mov qword rdx, [rsi+8*5]
	; Skip rsi because we are using it
	; mov qword rax, [rsi+8*6]
	mov qword rdi, [rsi+8*7]
	mov qword rbp, [rsi+8*8]
	mov qword r8, [rsi+8*9]
	mov qword r9, [rsi+8*10]
	mov qword r10, [rsi+8*11]
	mov qword r11, [rsi+8*12]
	mov qword r12, [rsi+8*13]
	mov qword r13, [rsi+8*14]
	mov qword r14, [rsi+8*15]
	mov qword r15, [rsi+8*16]

	; Order of pushes for retq
	; ss
	; rsp
	; rflags
	; cs
	; rip

	; cr3
	mov rax, [rsi+8*18]
	; set highest 4 bits to 0 bit 60 and 63 must be 0 the others we don't
	; need, yet.
	and rax, 0x0000ffffffffffff
	mov cr3, rax

	; ss
	mov rax, [rsi+8*20]
	; rsp
	mov qword rbx, [rsi+8*0]
	; switch stack here because current stack became unavailable after cr3
	; load
	mov rsp, rbx

	; Bug: 128 is the size of the red zone which user level programs like
	; Doom use by default. A red zone is memory leaf functions can use
	; without setting up the stack correctly. By not considering this I
	; accidentally clobbered it which resulted in random crashes. Sometimes
	; it just worked perfectly.. hard to debug.
	;
	; TODO: build iret stack on kernel stack
	;
	; My_SetPanning: channel=2 left=13 right=82
	; schedule: switching to task: 0xffff832000200020 at 0x600a12
	; interrupt: Page Fault Exception
	; rflags: 66179, ss: 27, cs: 35
	; rsp: 0x7ffffffffe50, ip: 0x600a25
	; p: 0, wr: 1, us: 1, rsvd: 0, id: 0, pk: 0, ss: 0, hlat: 0
	; fault address: 0x3e
	;
	sub rsp, 128

	; push ss then rsp
	push rax
	push rbx

	; rflags
	mov qword rax, [rsi+8*17]
	push rax

	; cs
	; We have to set RPL = 3
	; ref: Vol 3 3.4.2 Segment Selectors
	; push 0x20 | 3
	mov rax, [rsi+8*19]
	push rax

	; rip
	mov qword rax, [rsi+8*1]
	push rax

	; restore rax
	mov qword rax, [rsi+8*2]

	; restore rbx
	mov qword rbx, [rsi+8*3]

	; last we can overwrite rsi
	; I do this here because once cr3 is changed we may not be able to
	; access this.
	mov qword rsi, [rsi+8*6]

	; The code initializes a task with the interrupt flag IF=0 which
	; disables interrupts. For now we enable them here manually.
	; Should maybe initialize differently.
	; Also, the new schedule code disables interrupts and we want to enable
	; them again.


	; So here it goes. This sti enabled interrupts in syscalls that had
	;interrupts disabled once they were switched once. Because there is no
	;interrupt stack set I probably get the exception. It would also work if
	;I had a kernel stack per process. Then the interrupt would run inside
	;that, which is not super nice but maybe ok.

	;sti
	iretq

;; https://stackoverflow.com/a/48597025
;; nasm will optimize mov rax, 1. One has to be specific on the size.
;; mov eax, 1
;; mov rax, strict dword 1
;; mov rax, strict qword 1
