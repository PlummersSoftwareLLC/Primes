%ifndef SIMD_THRESHOLD
%define SIMD_THRESHOLD 128
%endif
%if SIMD_THRESHOLD < 17 || SIMD_THRESHOLD > 512
%error Invalid SIMD_THRESHOLD
%endif
%define MASK_BYTES (((SIMD_THRESHOLD * 32 + 15) / 16) * 16)
%ifndef GROUP_MASKS
%define GROUP_MASKS 2
%endif
%if GROUP_MASKS < 2 || GROUP_MASKS > 4
%error Invalid GROUP_MASKS
%endif
%define PAIR_MASKS 1
%define EXTRA_FRAME (3*MASK_BYTES+128)
default rel
%ifndef VUNROLL
%define VUNROLL 4
%endif
%if VUNROLL != 1 && VUNROLL != 2 && VUNROLL != 4 && VUNROLL != 8
%error Invalid VUNROLL
%endif
global sieve_create, sieve_run, sieve_count, sieve_destroy
extern calloc, free
section .rodata
residues: db 1,7,11,13,17,19,23,29
wheel_gaps: db 0,6,0,0,0,0,0,4,0,0,0,2,0,4,0,0,0,2,0,4,0,0,0,6,0,0,0,0,0,2
masks: db 0,1,0,0,0,0,0,2,0,0,0,4,0,8,0,0,0,16,0,32,0,0,0,64,0,0,0,0,0,128
section .text
; struct: limit, blocks, bitmap
sieve_create:
    push rbx
    push r12
    push r13
    mov rbx,rdi
    cmp rbx,1000000000
    ja .fail
    mov edi,1
    mov esi,24
    call calloc wrt ..plt
    test rax,rax
    jz .fail
    mov r12,rax
    mov [r12],rbx
    mov rax,rbx
    xor edx,edx
    mov ecx,30
    div rcx
    lea r13,[rax+1]
    mov [r12+8],r13
    mov rdi,r13
    mov esi,1
    call calloc wrt ..plt
    test rax,rax
    jz .free_struct
    mov [r12+16],rax
    mov rax,r12
    jmp .done
.free_struct:
    mov rdi,r12
    call free wrt ..plt
.fail:
    xor eax,eax
.done:
    pop r13
    pop r12
    pop rbx
    ret
sieve_destroy:
    test rdi,rdi
    jz .done
    push rbx
    mov rbx,rdi
    mov rdi,[rbx+16]
    call free wrt ..plt
    mov rdi,rbx
    call free wrt ..plt
    pop rbx
.done:
    ret
; p in r12, bitmap r13, limit r14, blocks r15
sieve_run:
    push rbx
    push r12
    push r13
    push r14
    push r15
    mov r14,[rdi]
    mov r15,[rdi+8]
    mov r13,[rdi+16]
    ; Generate a 1001-byte periodic composite pattern (7*11*13).
    ; Each stream starts at the first positive candidate multiplier.
    sub rsp,1008
    mov rdi,rsp
    xor eax,eax
    mov ecx,126
    rep stosq
    lea rbx,[masks]
    mov r12d,7
.pre_prime:
    lea rsi,[residues]
    xor r8d,r8d
.pre_stream:
    movzx eax,byte [rsi+r8]
    imul rax,r12
    xor edx,edx
    mov ecx,30
    div rcx
    movzx r10d,byte [rbx+rdx]
.pre_mark:
    or byte [rsp+rax],r10b
    add rax,r12
    cmp rax,1001
    jb .pre_mark
    inc r8
    cmp r8,8
    jb .pre_stream
    cmp r12,7
    jne .pre_after7
    mov r12d,11
    jmp .pre_prime
.pre_after7:
    cmp r12,11
    jne .pre_copy
    mov r12d,13
    jmp .pre_prime
.pre_copy:
    mov rdi,r13
    mov r9,r15
.pre_tile:
    mov rsi,rsp
    mov ecx,1001
    cmp r9,rcx
    cmovb rcx,r9
    sub r9,rcx
    rep movsb
    test r9,r9
    jnz .pre_tile
    add rsp,1008
    ; Restore the presieve primes themselves and exclude 1.
    and byte [r13],0xf1
    or byte [r13],1
    mov r12d,17
.prime:
    mov rax,r12
    imul rax,r12
    cmp rax,r14
    ja .done
    mov rax,r12
    xor edx,edx
    mov ecx,30
    div rcx
    movzx ecx,byte [rbx+rdx]
    test ecx,ecx
    jz .next
    test byte [r13+rax],cl
    jnz .next
    ; Small primes: build a p-byte periodic mask, repeat it 32 times.
    cmp r12,SIMD_THRESHOLD
    jae .scalar
    sub rsp,MASK_BYTES
    mov rdi,rsp
    xor eax,eax
    mov rcx,r12
    rep stosb
    lea rsi,[residues]
    xor r8d,r8d
.mask_stream:
    movzx eax,byte [rsi+r8]
    imul rax,r12
    xor edx,edx
    mov ecx,30
    div rcx
    movzx ecx,byte [rbx+rdx]
    or byte [rsp+rax],cl
    inc r8
    cmp r8,8
    jb .mask_stream
    ; Expand the mask by doubling, to 32*p bytes.
    mov r9,r12
    mov r8d,5
.expand:
    mov rsi,rsp
    lea rdi,[rsp+r9]
    mov rcx,r9
    rep movsb
    shl r9,1
    dec r8d
    jnz .expand
%if GROUP_MASKS > 2
    ; First mask already built. Reserve three more slots and metadata.
    sub rsp,EXTRA_FRAME
    mov [rsp+3*MASK_BYTES],r12 ; first prime
    mov [rsp+3*MASK_BYTES+32],r9 ; first period
    mov qword [rsp+3*MASK_BYTES+64],1 ; count
    lea r8,[r12+2]
.group_find:
    cmp r8,SIMD_THRESHOLD
    jae .group_ready
    mov rax,r8
    imul rax,r8
    cmp rax,r14
    ja .group_ready
    mov rax,[rsp+3*MASK_BYTES]
    imul rax,rax
    cmp r8,rax
    jae .group_ready
    mov rax,r8
    xor edx,edx
    mov ecx,30
    div rcx
    movzx ecx,byte [rbx+rdx]
    test ecx,ecx
    jz .group_next
    test byte [r13+rax],cl
    jnz .group_next
    mov r12,r8
    mov r11,[rsp+3*MASK_BYTES+64]
    mov [rsp+3*MASK_BYTES+r11*8],r12
    mov r10,r11
    dec r10
    imul r10,MASK_BYTES
    add r10,rsp
    mov rdi,r10
    xor eax,eax
    mov rcx,r12
    rep stosb
    lea rsi,[residues]
    xor r8d,r8d
.group_mask:
    movzx eax,byte [rsi+r8]
    imul rax,r12
    xor edx,edx
    mov ecx,30
    div rcx
    movzx ecx,byte [rbx+rdx]
    or byte [r10+rax],cl
    inc r8
    cmp r8,8
    jb .group_mask
    mov r9,r12
    mov r8d,5
.group_expand:
    mov rsi,r10
    lea rdi,[r10+r9]
    mov rcx,r9
    rep movsb
    shl r9,1
    dec r8d
    jnz .group_expand
    mov [rsp+3*MASK_BYTES+32+r11*8],r9
    inc r11
    mov [rsp+3*MASK_BYTES+64],r11
    cmp r11,GROUP_MASKS
    jae .group_ready
    mov r8,r12
.group_next:
    add r8,2
    jmp .group_find
.group_ready:
    ; Partial groups use the same kernel with zero masks in unused slots.
    mov r11,[rsp+3*MASK_BYTES+64]
.group_pad:
    cmp r11,GROUP_MASKS
    jae .group_init
    mov rdi,r11
    dec rdi
    imul rdi,MASK_BYTES
    add rdi,rsp
    xor eax,eax
    mov ecx,MASK_BYTES/8
    rep stosq
    mov qword [rsp+3*MASK_BYTES+32+r11*8],MASK_BYTES
    inc r11
    jmp .group_pad
.group_init:
    ; rdx,rsi,rdi,r9 offsets; r8 destination; rcx span end.
    xor edx,edx
    xor esi,esi
    xor edi,edi
    xor r9d,r9d
    xor r8d,r8d
.group_span:
    mov rcx,r15
    and rcx,-32
    cmp r8,rcx
    jae .group_tail
    sub rcx,r8
%if GROUP_MASKS > 0
    mov rax,[rsp+3*MASK_BYTES+32]
    sub rax,rdx
    cmp rcx,rax
    cmova rcx,rax
%endif
%if GROUP_MASKS > 1
    mov rax,[rsp+3*MASK_BYTES+40]
    sub rax,rsi
    cmp rcx,rax
    cmova rcx,rax
%endif
%if GROUP_MASKS > 2
    mov rax,[rsp+3*MASK_BYTES+48]
    sub rax,rdi
    cmp rcx,rax
    cmova rcx,rax
%endif
%if GROUP_MASKS > 3
    mov rax,[rsp+3*MASK_BYTES+56]
    sub rax,r9
    cmp rcx,rax
    cmova rcx,rax
%endif
    add rcx,r8
    lea r10,[r8+128]
    cmp r10,rcx
    ja .group_narrow
    align 16
.group_wide:
%assign goff 0
%rep 4
%if GROUP_MASKS > 0
    vmovdqu ymm0,[rsp+rdx+EXTRA_FRAME+goff]
%endif
%if GROUP_MASKS > 1
    vpor ymm0,ymm0,[rsp+rsi+0+goff]
%endif
%if GROUP_MASKS > 2
    vpor ymm0,ymm0,[rsp+rdi+MASK_BYTES+goff]
%endif
%if GROUP_MASKS > 3
    vpor ymm0,ymm0,[rsp+r9+2*MASK_BYTES+goff]
%endif
    vpor ymm0,ymm0,[r13+r8+goff]
    vmovdqu [r13+r8+goff],ymm0
%assign goff goff+32
%endrep
    add r8,128
    add rdx,128
    add rsi,128
    add rdi,128
    add r9,128
    lea r10,[r8+128]
    cmp r10,rcx
    jbe .group_wide
.group_narrow:
    cmp r8,rcx
    jae .group_wrap
%if GROUP_MASKS > 0
    vmovdqu ymm0,[rsp+rdx+EXTRA_FRAME]
%endif
%if GROUP_MASKS > 1
    vpor ymm0,ymm0,[rsp+rsi+0]
%endif
%if GROUP_MASKS > 2
    vpor ymm0,ymm0,[rsp+rdi+MASK_BYTES]
%endif
%if GROUP_MASKS > 3
    vpor ymm0,ymm0,[rsp+r9+2*MASK_BYTES]
%endif
    vpor ymm0,ymm0,[r13+r8]
    vmovdqu [r13+r8],ymm0
    add r8,32
    add rdx,32
    add rsi,32
    add rdi,32
    add r9,32
    jmp .group_narrow
.group_wrap:
    xor eax,eax
%if GROUP_MASKS > 0
    cmp rdx,[rsp+3*MASK_BYTES+32]
    cmove rdx,rax
%endif
%if GROUP_MASKS > 1
    cmp rsi,[rsp+3*MASK_BYTES+40]
    cmove rsi,rax
%endif
%if GROUP_MASKS > 2
    cmp rdi,[rsp+3*MASK_BYTES+48]
    cmove rdi,rax
%endif
%if GROUP_MASKS > 3
    cmp r9,[rsp+3*MASK_BYTES+56]
    cmove r9,rax
%endif
    jmp .group_span
.group_tail:
    cmp r8,r15
    jae .group_restore
%if GROUP_MASKS > 0
    mov al,[rsp+rdx+EXTRA_FRAME]
%endif
%if GROUP_MASKS > 1
    or al,[rsp+rsi+0]
%endif
%if GROUP_MASKS > 2
    or al,[rsp+rdi+MASK_BYTES]
%endif
%if GROUP_MASKS > 3
    or al,[rsp+r9+2*MASK_BYTES]
%endif
    or [r13+r8],al
    inc r8
    xor eax,eax
%if GROUP_MASKS > 0
    inc rdx
    cmp rdx,[rsp+3*MASK_BYTES+32]
    cmove rdx,rax
%endif
%if GROUP_MASKS > 1
    inc rsi
    cmp rsi,[rsp+3*MASK_BYTES+40]
    cmove rsi,rax
%endif
%if GROUP_MASKS > 2
    inc rdi
    cmp rdi,[rsp+3*MASK_BYTES+48]
    cmove rdi,rax
%endif
%if GROUP_MASKS > 3
    inc r9
    cmp r9,[rsp+3*MASK_BYTES+56]
    cmove r9,rax
%endif
    jmp .group_tail
.group_restore:
    vzeroupper
    xor r8d,r8d
.group_restore_loop:
    mov rax,[rsp+3*MASK_BYTES+r8*8]
    xor edx,edx
    mov ecx,30
    div rcx
    mov cl,[rbx+rdx]
    not cl
    and [r13+rax],cl
    inc r8
    cmp r8,[rsp+3*MASK_BYTES+64]
    jb .group_restore_loop
    add rsp,EXTRA_FRAME+MASK_BYTES
    jmp .next
%else
%if PAIR_MASKS
    ; Find the next unmarked wheel candidate. Below p*p it cannot
    ; have p as a factor, so discovery is valid before applying p.
    lea r8,[r12+2]
.pair_find:
    cmp r8,SIMD_THRESHOLD
    jae .pair_skip
    mov rax,r8
    imul rax,r8
    cmp rax,r14
    ja .pair_skip
    mov rax,r12
    imul rax,r12
    cmp r8,rax
    jae .pair_skip
    mov rax,r8
    xor edx,edx
    mov ecx,30
    div rcx
    movzx ecx,byte [rbx+rdx]
    test ecx,ecx
    jz .pair_next
    test byte [r13+rax],cl
    jz .pair_found
.pair_next:
    add r8,2
    jmp .pair_find
.pair_found:
    sub rsp,MASK_BYTES+32
    mov [rsp+MASK_BYTES],r12
    mov [rsp+MASK_BYTES+8],r9
    mov r12,r8
    mov rdi,rsp
    xor eax,eax
    mov rcx,r12
    rep stosb
    lea rsi,[residues]
    xor r8d,r8d
.pair_mask:
    movzx eax,byte [rsi+r8]
    imul rax,r12
    xor edx,edx
    mov ecx,30
    div rcx
    movzx ecx,byte [rbx+rdx]
    or byte [rsp+rax],cl
    inc r8
    cmp r8,8
    jb .pair_mask
    mov r9,r12
    mov r8d,5
.pair_expand:
    mov rsi,rsp
    lea rdi,[rsp+r9]
    mov rcx,r9
    rep movsb
    shl r9,1
    dec r8d
    jnz .pair_expand
    ; rdx = second mask offset, rsi = first mask offset.
    ; rdi = first mask period, r9 = second mask period.
    mov rdi,[rsp+MASK_BYTES+8]
    xor edx,edx
    xor esi,esi
    xor r8d,r8d
    mov r11,r15
    and r11,-32
.pair_span:
    cmp r8,r11
    jae .pair_tail
    mov rcx,r11
    sub rcx,r8
    mov rax,r9
    sub rax,rdx
    cmp rcx,rax
    cmova rcx,rax
    mov rax,rdi
    sub rax,rsi
    cmp rcx,rax
    cmova rcx,rax
    add rcx,r8
    lea r10,[r8+128]
    cmp r10,rcx
    ja .pair_narrow
    align 16
.pair_wide:
%assign poff 0
%rep 4
    vmovdqu ymm0,[rsp+rdx+poff]
    vpor ymm0,ymm0,[rsp+rsi+MASK_BYTES+32+poff]
    vpor ymm0,ymm0,[r13+r8+poff]
    vmovdqu [r13+r8+poff],ymm0
%assign poff poff+32
%endrep
    add r8,128
    add rdx,128
    add rsi,128
    lea r10,[r8+128]
    cmp r10,rcx
    jbe .pair_wide
.pair_narrow:
    cmp r8,rcx
    jae .pair_wrap
    vmovdqu ymm0,[rsp+rdx]
    vpor ymm0,ymm0,[rsp+rsi+MASK_BYTES+32]
    vpor ymm0,ymm0,[r13+r8]
    vmovdqu [r13+r8],ymm0
    add r8,32
    add rdx,32
    add rsi,32
    jmp .pair_narrow
.pair_wrap:
    xor eax,eax
    cmp rdx,r9
    cmove rdx,rax
    cmp rsi,rdi
    cmove rsi,rax
    jmp .pair_span
.pair_tail:
    cmp r8,r15
    jae .pair_restore
    mov al,[rsp+rdx]
    or al,[rsp+rsi+MASK_BYTES+32]
    or [r13+r8],al
    inc r8
    inc rdx
    inc rsi
    xor eax,eax
    cmp rdx,r9
    cmove rdx,rax
    cmp rsi,rdi
    cmove rsi,rax
    jmp .pair_tail
.pair_restore:
    vzeroupper
    mov rax,[rsp+MASK_BYTES]
    xor edx,edx
    mov ecx,30
    div rcx
    mov cl,[rbx+rdx]
    not cl
    and [r13+rax],cl
    add rsp,MASK_BYTES+32
    ; Existing restore path clears q and releases first mask.
    jmp .restore_prime
.pair_skip:
%endif
%endif
    ; Preserve p itself, which the periodic mask would mark.
    ; All smaller multiples are already composite, so marking them is safe.
    xor r8d,r8d
    mov r11,r15
    and r11,-32
.vector:
    cmp r8,r11
    jae .vector_tail
    xor edx,edx
%if VUNROLL > 1
    ; Number of bytes available in both the mask and destination.
    mov rcx,r11
    sub rcx,r8
    mov rax,r9
    sub rax,rdx
    cmp rcx,rax
    cmova rcx,rax
    and rcx,-(32*VUNROLL)
    jz .vector_chunk
    add rcx,r8
    align 16
.vector_wide:
%assign off 0
%rep VUNROLL
    vmovdqu ymm0,[rsp+rdx+off]
    vpor ymm0,ymm0,[r13+r8+off]
    vmovdqu [r13+r8+off],ymm0
%assign off off+32
%endrep
    add r8,32*VUNROLL
    add rdx,32*VUNROLL
    cmp r8,rcx
    jb .vector_wide
    cmp r8,r11
    jae .tail_mask_offset
    cmp rdx,r9
    jae .vector
%endif
.vector_chunk:
    vmovdqu ymm0,[rsp+rdx]
    vpor ymm0,ymm0,[r13+r8]
    vmovdqu [r13+r8],ymm0
    add r8,32
    add rdx,32
    cmp r8,r11
    jae .tail_mask_offset
    cmp rdx,r9
    jb .vector_chunk
    jmp .vector
.tail_mask_offset:
    cmp rdx,r9
    jb .tail_bytes
    xor edx,edx
    jmp .tail_bytes
.vector_tail:
    xor edx,edx
.tail_bytes:
    cmp r8,r15
    jae .restore_prime
    mov al,[rsp+rdx]
    or [r13+r8],al
    inc r8
    inc rdx
    cmp rdx,r9
    jb .tail_bytes
    xor edx,edx
    jmp .tail_bytes
.restore_prime:
    vzeroupper
    mov rax,r12
    xor edx,edx
    mov ecx,30
    div rcx
    mov cl,[rbx+rdx]
    not cl
    and [r13+rax],cl
    add rsp,MASK_BYTES
    jmp .next
.scalar:
    ; Iterate eight valid multipliers, starting at p.
    mov r8,r12
    lea r9,[r12+30]
.stream:
    mov rax,r8
    imul rax,r12
    cmp rax,r14
    ja .next
    ; All products are <= 1e9, so 32-bit reciprocal division is exact.
    mov esi,eax
    mov eax,esi
    mov ecx,0x88888889
    imul rax,rcx
    shr rax,36
    imul edx,eax,30
    sub esi,edx
    movzx r10d,byte [rbx+rsi]
    lea r11,[r15-1]
    imul ecx,r11d,30
    add ecx,esi
    cmp rcx,r14
    jbe .bound_ready
    dec r11
.bound_ready:
    ; Eight stores per loop, with a bounded scalar tail.
    lea rdi,[r12*8]
    mov rdx,r11
    sub rdx,r12
    jc .mark
    lea rcx,[r12*4]
    sub rdx,rcx
    jc .mark
    lea rcx,[r12*2]
    sub rdx,rcx
    jc .mark
    cmp rax,rdx
    ja .mark
    align 16
.bulk:
    lea rsi,[r13+rax]
    or byte [rsi],r10b
    or byte [rsi+r12],r10b
    or byte [rsi+r12*2],r10b
    lea rcx,[r12+r12*2]
    or byte [rsi+rcx],r10b
    lea rsi,[rsi+r12*4]
    or byte [rsi],r10b
    or byte [rsi+r12],r10b
    or byte [rsi+r12*2],r10b
    or byte [rsi+rcx],r10b
    add rax,rdi
    cmp rax,rdx
    jbe .bulk
    cmp rax,r11
    ja .next_stream
    align 16
.mark:
    or byte [r13+rax],r10b
    add rax,r12
    cmp rax,r11
    jbe .mark
.next_stream:
    mov eax,r8d
    mov ecx,0x88888889
    imul rax,rcx
    shr rax,36
    imul eax,eax,30
    mov edx,r8d
    sub edx,eax
    lea rcx,[wheel_gaps]
    movzx eax,byte [rcx+rdx]
    add r8,rax
    cmp r8,r9
    jb .stream
.next:
    add r12,2
    jmp .prime
.done:
    pop r15
    pop r14
    pop r13
    pop r12
    pop rbx
    ret
sieve_count:
    mov r8,[rdi]
    mov r9,[rdi+16]
    xor r10d,r10d
    cmp r8,2
    setae r10b
    xor eax,eax
    cmp r8,3
    setae al
    add r10,rax
    xor eax,eax
    cmp r8,5
    setae al
    add r10,rax
    mov rax,r8
    xor edx,edx
    mov ecx,30
    div rcx
    mov r8,rdx
    mov r11,rax
    xor ecx,ecx
.full:
    cmp rcx,r11
    jae .tail
    movzx eax,byte [r9+rcx]
    popcnt eax,eax
    add r10,8
    sub r10,rax
    inc rcx
    jmp .full
.tail:
    lea rdi,[residues]
    movzx edx,byte [r9+r11]
    xor ecx,ecx
.bit:
    cmp rcx,8
    jae .done
    movzx eax,byte [rdi+rcx]
    cmp rax,r8
    ja .done
    bt edx,ecx
    jc .skip
    inc r10
.skip:
    inc ecx
    jmp .bit
.done:
    mov rax,r10
    ret
section .note.GNU-stack noalloc noexec nowrite progbits
