bits 64

extern main
global _main
_main:
	; _main wraps the user main to clean up after it ends
	; main expects argc, argv
	mov rdi, 0
	mov rsi, 0
	call main

	mov rdi, 1
	syscall


global _syscall
_syscall:
	; rdi is set by C code.
	syscall
	ret

global _printf
_printf:
	push rdi
	push rsi
	push rdx
	push rcx

	pop r8
	; rcx is overridden by syscall so we save it
	pop r9
	pop rdx
	pop rsi

	mov rdi, 110
	syscall
	ret

global _heap_grow
_heap_grow:
	push rdi
	push rsi
	push rdx
	push rcx

	pop r8
	; rcx is overridden by syscall so we save it
	pop r9
	pop rdx
	pop rsi

	mov rdi, 10
	syscall
	ret

global _exit
_exit:
	push rdi
	push rsi
	push rdx
	push rcx

	pop r8
	; rcx is overridden by syscall so we save it
	pop r9
	pop rdx
	pop rsi

	mov rdi, 1
	syscall

global _fopen
_fopen:
	push rdi
	push rsi
	push rdx
	push rcx

	pop r8
	; rcx is overridden by syscall so we save it
	pop r9
	pop rdx
	pop rsi

	mov rdi, 200

	syscall
	ret

global _fread
_fread:
	push rdi
	push rsi
	push rdx
	push rcx

	pop r8
	; rcx is overridden by syscall so we save it
	pop r9
	pop rdx
	pop rsi

	mov rdi, 202

	syscall
	ret

global _fseek
_fseek:
	push rdi
	push rsi
	push rdx
	push rcx

	pop r8
	; rcx is overridden by syscall so we save it
	pop r9
	pop rdx
	pop rsi

	mov rdi, 203

	syscall
	ret

global _ftell
_ftell:
	push rdi
	push rsi
	push rdx
	push rcx

	pop r8
	; rcx is overridden by syscall so we save it
	pop r9
	pop rdx
	pop rsi

	mov rdi, 204

	syscall
	ret

global _sleep
_sleep:
	push rdi
	push rsi
	push rdx
	push rcx

	pop r8
	; rcx is overridden by syscall so we save it
	pop r9
	pop rdx
	pop rsi

	mov rdi, 20

	syscall
	ret

global _getticks
_getticks:
	push rdi
	push rsi
	push rdx
	push rcx

	pop r8
	; rcx is overridden by syscall so we save it
	pop r9
	pop rdx
	pop rsi

	mov rdi, 21

	syscall
	ret

global _render
_render:
	push rdi
	push rsi
	push rdx
	push rcx

	pop r8
	; rcx is overridden by syscall so we save it
	pop r9
	pop rdx
	pop rsi

	mov rdi, 30

	syscall
	ret

global _snd_flush
_snd_flush:
	push rdi
	push rsi
	push rdx
	push rcx

	pop r8
	; rcx is overridden by syscall so we save it
	pop r9
	pop rdx
	pop rsi

	mov rdi, 40

	syscall
	ret

global _kbd_getkeys
_kbd_getkeys:
	push rdi
	push rsi
	push rdx
	push rcx

	pop r8
	; rcx is overridden by syscall so we save it
	pop r9
	pop rdx
	pop rsi

	mov rdi, 50

	syscall
	ret
