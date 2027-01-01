default rel
global main
extern sieve_create,sieve_run,sieve_count,sieve_destroy
extern clock_gettime,strtoull,printf,fprintf,stderr
extern pthread_create,pthread_join,calloc,free,sched_yield
; Each worker owns a 64-byte record: handle, passes, count, error.
section .bss
alignb 64
start_gate: resd 1
alignb 64
deadline: resq 1
limit: resq 1
section .rodata
fmt: db 'bilbs84-PrimeChatGPTASM;%lu;%lu.%09lu;%lu;algorithm=wheel,faithful=yes,bits=1',10,0
countfmt: db 'Count: %lu primes',10,0
err: db 'Invalid arguments, thread/allocation failure or incorrect prime count',10,0
section .text
now_ns:
    sub rsp,24
    mov edi,1
    mov rsi,rsp
    call clock_gettime wrt ..plt
    imul rax,[rsp],1000000000
    add rax,[rsp+8]
    add rsp,24
    ret
worker:
    push rbx
    push r12
    push r13
    mov rbx,rdi
    xor r12d,r12d
.wait:
    mov eax,[start_gate]
    test eax,eax
    jnz .released
    pause
    jmp .wait
.released:
    cmp eax,1
    jne .done
.loop:
    mov rdi,[limit]
    call sieve_create
    test rax,rax
    jz .fail
    mov r13,rax
    mov rdi,r13
    call sieve_run
    inc r12
    call now_ns
    cmp rax,[deadline]
    jae .finish
    mov rdi,r13
    call sieve_destroy
    jmp .loop
.finish:
    mov rdi,r13
    call sieve_count
    mov [rbx+16],rax
    mov rdi,r13
    call sieve_destroy
    mov [rbx+8],r12
    jmp .done
.fail:
    mov qword [rbx+24],1
.done:
    xor eax,eax
    pop r13
    pop r12
    pop rbx
    ret
main:
    push rbx
    push r12
    push r13
    push r14
    push r15
    sub rsp,48
    ; locals: duration, start, elapsed, aggregate, count, error
    mov rbx,rsi
    mov r12d,edi
    mov qword [rsp],5
    mov qword [limit],1000000
    mov r13d,1
    cmp r12d,4
    ja .fail
    cmp r12d,2
    jb .args_done
    mov rdi,[rbx+8]
    xor esi,esi
    mov edx,10
    call strtoull wrt ..plt
    mov [rsp],rax
    cmp r12d,3
    jb .args_done
    mov rdi,[rbx+16]
    xor esi,esi
    mov edx,10
    call strtoull wrt ..plt
    mov [limit],rax
    cmp r12d,4
    jb .args_done
    mov rdi,[rbx+24]
    xor esi,esi
    mov edx,10
    call strtoull wrt ..plt
    mov r13,rax
.args_done:
    cmp qword [rsp],1
    jb .fail
    cmp qword [rsp],86400
    ja .fail
    cmp qword [limit],1000000000
    ja .fail
    cmp r13,1
    jb .fail
    cmp r13,256
    ja .fail
    imul rax,[rsp],1000000000
    mov [rsp],rax
    mov rdi,r13
    mov esi,64
    call calloc wrt ..plt
    test rax,rax
    jz .fail
    mov r14,rax
    xor r15d,r15d
    mov qword [rsp+24],0
    mov qword [rsp+40],0
    cmp r13,1
    je .single
.create:
    mov rbx,r15
    shl rbx,6
    add rbx,r14
    mov rdi,rbx
    xor esi,esi
    lea rdx,[worker]
    mov rcx,rbx
    call pthread_create wrt ..plt
    test eax,eax
    jnz .cancel
    inc r15
    cmp r15,r13
    jb .create
    call now_ns
    mov [rsp+8],rax
    add rax,[rsp]
    mov [deadline],rax
    mov dword [start_gate],1
    jmp .join_start
.single:
    call now_ns
    mov [rsp+8],rax
    add rax,[rsp]
    mov [deadline],rax
    mov dword [start_gate],1
    mov rdi,r14
    call worker
    jmp .collect_start
.cancel:
    mov qword [rsp+40],1
    mov dword [start_gate],2
.join_start:
    xor ebx,ebx
.join:
    cmp rbx,r15
    jae .joined
    mov rax,rbx
    shl rax,6
    mov rdi,[r14+rax]
    xor esi,esi
    call pthread_join wrt ..plt
    test eax,eax
    jz .joined_one
    ; Cannot safely release records if a join failed; exit process.
    jmp .fail
.joined_one:
    inc rbx
    jmp .join
.joined:
    cmp qword [rsp+40],0
    jne .free_fail
.collect_start:
    call now_ns
    sub rax,[rsp+8]
    mov [rsp+16],rax
    mov rax,[r14+16]
    mov [rsp+32],rax
    xor ebx,ebx
.collect:
    mov rax,rbx
    shl rax,6
    lea rdx,[r14+rax]
    cmp qword [rdx+24],0
    jne .free_fail
    mov rax,[rdx+8]
    test rax,rax
    jz .free_fail
    add [rsp+24],rax
    mov rax,[rdx+16]
    cmp rax,[rsp+32]
    jne .free_fail
    inc rbx
    cmp rbx,r13
    jb .collect
    cmp qword [limit],1000000
    jne .report
    cmp qword [rsp+32],78498
    jne .free_fail
.report:
    mov rdi,r14
    call free wrt ..plt
    mov rax,[rel stderr wrt ..got]
    mov rdi,[rax]
    lea rsi,[countfmt]
    mov rdx,[rsp+32]
    xor eax,eax
    call fprintf wrt ..plt
    mov rax,[rsp+16]
    xor edx,edx
    mov ecx,1000000000
    div rcx
    mov rcx,rdx
    mov rdx,rax
    mov rsi,[rsp+24]
    mov r8,r13
    lea rdi,[fmt]
    xor eax,eax
    call printf wrt ..plt
    xor eax,eax
    jmp .done
.free_fail:
    mov rdi,r14
    call free wrt ..plt
.fail:
    mov rax,[rel stderr wrt ..got]
    mov rdi,[rax]
    lea rsi,[err]
    xor eax,eax
    call fprintf wrt ..plt
    mov eax,1
.done:
    add rsp,48
    pop r15
    pop r14
    pop r13
    pop r12
    pop rbx
    ret
section .note.GNU-stack noalloc noexec nowrite progbits
