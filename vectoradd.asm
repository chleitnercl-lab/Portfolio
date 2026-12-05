section .data
einVecA db "Enter Vektor a"
einVecA_len equ $ - einVecA
einVecB db "Enter Vektor b"
einVecB_len equ $ - einVecB

section .bss
input resd 16
input_len equ $ - input
vecA resd 4
vecB resd 4
result resd 4

section .text

    global _start
_start:
; display erstes eingabe
mov eax,4
mov ebx,1
mov ecx, einVecA
mov edx,einVecA_len
int 0x80

; read input
mov eax,3
mov ebx,0
mov ecx,input
mov edx, input_len
int 0x80

; in zahlenwerte umrechnen mit schleife
mov esi, input ; pointer auf eingang
mov edi, vecA ; pointer auf ausgang
mov ecx, 4 ; anzahl der eingabe
umwandlung1_loop:
    movzx eax, byte [esi]
    sub eax, '0'
    mov [edi], eax
    inc esi
    add edi, 4
    loop umwandlung1_loop
; auf vector register legen
movdqu xmm0, [vecA] 

; display zweite eingabe
mov eax,4
mov ebx,1
mov ecx,einVecB
mov edx,einVecB_len
int 0x80

; read input
mov eax,3
mov ebx,0
mov ecx,input
mov edx, input_len
int 0x80

; in zahlenwerte umrechnen mit schleife
mov esi, input ; pointer auf eingang
mov edi, vecB ; pointer auf ausgang
mov ecx, 4 ; anzahl der eingabe
umwandlung2_loop:
    movzx eax, byte [esi]
    sub eax, '0'
    mov [edi], eax
    inc esi
    add edi, 4
    loop umwandlung2_loop
; auf vector register legen
movdqu xmm1, [vecB] 


; add vecB zu vecA
paddd xmm0, xmm1
movdqu [result], xmm0

; ausgeben von result
mov esi, result
mov ebp, 4
ausgabe_loop:
    ; zu ASCII
    mov eax, [esi]
    add al, '0'  
    mov [esi], al ; a lower a weil von hinten aufgefüllt wird

    ; auf schreiben umstellen
    mov eax, 4
    mov ebx, 1
    mov edx, 1
    mov ecx, esi
    int 0x80

    ; pointer auf nächstes byte schieben
    add esi, 4  
    dec ebp
    jnz ausgabe_loop

;end program
mov eax, 1
xor ebx,ebx
int 0x80