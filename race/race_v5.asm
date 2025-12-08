; Comment the following if you want the output to be a code block that can
; be LOADed across the serial port
snapshot equ true

;-------------
;
; Program code starts at $8000

                org $8000

if def snapshot
        ; output an SZX snapshot file
        output_szx "interrupt.szx", $8200,$8200
        output_bin "interrupt.bin", $8200, ends-$8200
else
        org .-9
        ; output an Interface 1 stream header
        output_bin "interupt.code", ., ends-.
        db 3            ; Type = CODE
        dw ends-.-8     ; Block length
        dw .+6          ; Block origin
        dw $ffff, $ffff ; Variable store and autorun for BASIC programs
endif

export_sym "interrupt.sym",0

SCREEN EQU 16384

BORDER MACRO ()
 OUT (254),A
MEND

                org $8200

                di
                push ix
                push iy
                ld (basic_sp+1),sp

                ; create the interrupt vector table
                ld hl,$8000
                ld de,$8001
                ld bc,$100
                ld (hl),$82
                ldir

                ; set interrupt mode 2 with vector register pointing to new vector table
                ld a,$80
                ld i,a
                im 2

                in a,(254)
                cpl
                and $1f
                jr nz, main

                ei

main:           halt
                jp main

                org $8282
inthandler:

 LD A, 1
 OUT (254),A

 LD A, (endy)
 LD E,A
 LD C,10
 CALL CLEAR_0816
 LD A, (endy)
 LD E,A
 LD C,19
 CALL CLEAR_0816
 LD A, (endy)
 LD E,A
 LD C,28
 CALL CLEAR_0816
 LD A, (endy)
 LD E,A
 LD C,37
 CALL CLEAR_0816

 LD A, (endy)
 LD E,A
 LD C,46
 CALL CLEAR_0816
 LD A, (endy)
 LD E,A
 LD C,55
 CALL CLEAR_0816
 LD A, (endy)
 LD E,A
 LD C,64
 CALL CLEAR_0816
 LD A, (endy)
 LD E,A
 LD C,73
 CALL CLEAR_0816

 LD A, (endy)
 LD E,A
 LD C,82
 CALL CLEAR_0816
 LD A, (endy)
 LD E,A
 LD C,91
 CALL CLEAR_0816
 LD A, (endy)
 LD E,A
 LD C,100
 CALL CLEAR_0816
 LD A, (endy)
 LD E,A
 LD C,109
 CALL CLEAR_0816

 LD A, (endy)
 LD E,A
 LD C,118
 CALL CLEAR_0816
 LD A, (endy)
 LD E,A
 LD C,127
 CALL CLEAR_0816
 LD A, (endy)
 LD E,A
 LD C,136
 CALL CLEAR_0816
 LD A, (endy)
 LD E,A
 LD C,145
 CALL CLEAR_0816

 LD A, 2
 OUT (254),A

 CALL MOVE_POINTS

 LD A, 4
 OUT (254),A

 LD A, (endy)
 LD E,A
 LD C, 10
 LD HL,car_rot_00_00
 CALL SPRITE_XOR_0816
 LD A, (endy)
 LD E,A
 LD C, 19
 LD HL,car_rot_01_00
 CALL SPRITE_XOR_0816
 LD A, (endy)
 LD E,A
 LD C, 28
 LD HL,car_rot_02_00
 CALL SPRITE_XOR_0816
 LD A, (endy)
 LD E,A
 LD C, 37
 LD HL,car_rot_03_00
 CALL SPRITE_XOR_0816

 LD A, (endy)
 LD E,A
 LD C, 46
 LD HL,car_rot_04_00
 CALL SPRITE_XOR_0816
 LD A, (endy)
 LD E,A
 LD C, 55
 LD HL,car_rot_05_00
 CALL SPRITE_XOR_0816
 LD A, (endy)
 LD E,A
 LD C, 64
 LD HL,car_rot_06_00
 CALL SPRITE_XOR_0816
 LD A, (endy)
 LD E,A
 LD C, 73
 LD HL,car_rot_07_00
 CALL SPRITE_XOR_0816

 LD A, (endy)
 LD E,A
 LD C, 82
 LD HL,car_rot_08_00
 CALL SPRITE_XOR_0816
 LD A, (endy)
 LD E,A
 LD C, 91
 LD HL,car_rot_09_00
 CALL SPRITE_XOR_0816
 LD A, (endy)
 LD E,A
 LD C, 100
 LD HL,car_rot_10_00
 CALL SPRITE_XOR_0816
 LD A, (endy)
 LD E,A
 LD C, 109
 LD HL,car_rot_11_00
 CALL SPRITE_XOR_0816

 LD A, (endy)
 LD E,A
 LD C, 118
 LD HL,car_rot_12_00
 CALL SPRITE_XOR_0816
 LD A, (endy)
 LD E,A
 LD C, 127
 LD HL,car_rot_13_00
 CALL SPRITE_XOR_0816
 LD A, (endy)
 LD E,A
 LD C, 136
 LD HL,car_rot_14_00
 CALL SPRITE_XOR_0816
 LD A, (endy)
 LD E,A
 LD C, 145
 LD HL,car_rot_15_00
 CALL SPRITE_XOR_0816



 LD A, 2
 OUT (254),A

 ei             ; enable interrupts and return from ISR
 reti

quit:           di                      ; Restore interrupt mode, stack pointer and index registers before return to BASIC
                ld a,$3f
                ld i,a
                im 1
basic_sp:       ld sp,0
                pop iy
                pop ix
                ei
                ret

sttx defb 12
stty defb 17
endx defb 95
endy defb 107
sdx defb 1
sdy defb 0 ;1
edx defb 0 ;1
edy defb 1

px defb 100
py defb 150

; keys = port bit 0   1   2 3 4
;        fefe     sht z   x c v
;        fdfe     a   s   d f g
;        fbfe     q   w   e r t
;        f7fe     1   2   3 4 5
;        effe     0   9   8 7 6
;        dffe     p   o   1 u y
;        bffe     ent l   k j h
;        7ffe     spc sym m n b

KEYBOARD
 LD BC,$FBFE     ; Load BC with the row port address
 IN A,(C)        ; Read the port into the accumulator
 AND $01         ; q
 JP NZ,Q_KEY_N   ; not pressed
  LD A, (px)
  DEC A
  LD (px), A
Q_KEY_N
 LD BC,$DFFE
 IN A,(C)
 AND $01
 JP NZ,P_KEY_N
  LD A, (px)
  INC A
  LD (px), A
P_KEY_N
  LD BC,$FEFE
 IN A,(C)
 AND $01
 JP NZ,Z_KEY_N
  LD A, (py)
  DEC A
  LD (py), A
Z_KEY_N
 LD BC,$7FFE
 IN A,(C)
 AND $01
 JP NZ,M_KEY_N
  LD A, (py)
  INC A
  LD (py), A
M_KEY_N
 RET

CLR_LINE MACRO ()
 LD A, (BC)         ; HI BYTE POS                #7 7
 LD H, A            ;                            #4 11
 INC B              ;                            #4 15
 LD A, (BC)         ; SCREEN V TABLE LO          #7 22
 ADD A, E           ; LO BYTE POS + HOR BYTE POS #4 26
 LD L, A            ;                            #4 30
MEND

CLR_LINE_EVEN_ODD MACRO ()
 LD A, (BC)         ; HI BYTE POS                #7 7
 LD H, A            ;                            #4 11
 INC B              ;                            #4 15
 LD A, (BC)         ; SCREEN V TABLE LO          #7 22
 ADD A, E           ; LO BYTE POS + HOR BYTE POS #4 26
 LD L, A            ;                            #4 30
MEND

CLR_LONG_EVEN_ODD_16 MACRO ()
 LD     (HL), D ; PUT SCREEN BYTE
 INC    L       ; NEXT HOR
 LD     (HL), D ; PUT SCREEN BYTE
 INC    H       ; NEXT VER
 LD     (HL), D ; PUT SCREEN BYTE
 DEC    L       ; PREV HOR
 LD     (HL), D ; PUT SCREEN BYTE
MEND

CLR_WORD_EVEN_ODD_16 MACRO ()
 LD     (HL), D ; PUT SCREEN BYTE
 INC    L       ; NEXT HOR
 LD     (HL), D ; PUT SCREEN BYTE
MEND

CLEAR_0816_V1      PROC
                LD  D, HIGH ScrBufY                 ; HOR BYTES
                LD  A, (DE)                         ; C=HOR BYTE POS
                LD  E,A

                LD  D,0

                SRL C
                JP  C, ODD_16

EVEN_16:        LD B, HIGH ScrBufEvenH
                CLR_LINE_EVEN_ODD () ; 0
                DEC B
                CLR_LONG_EVEN_ODD_16 ()
                INC C

                CLR_LINE_EVEN_ODD () ; 0
                DEC B
                CLR_LONG_EVEN_ODD_16 ()
                INC C

                CLR_LINE_EVEN_ODD () ; 2
                DEC B
                CLR_LONG_EVEN_ODD_16 ()
                INC C

                CLR_LINE_EVEN_ODD () ; 4
                DEC B
                CLR_LONG_EVEN_ODD_16 ()
                INC C

                CLR_LINE_EVEN_ODD () ; 6
                CLR_WORD_EVEN_ODD_16 () ; CLR_LONG_EVEN_ODD_16 ()
                RET

ODD_16:         LD B, HIGH ScrBufOddH
                CLR_LINE_EVEN_ODD () ; 0
                CLR_WORD_EVEN_ODD_16 ()
                INC C

                LD B, HIGH ScrBufEvenH
                CLR_LINE_EVEN_ODD () ; 1
                DEC B
                CLR_LONG_EVEN_ODD_16 ()
                INC C

                CLR_LINE_EVEN_ODD () ; 3
                DEC B
                CLR_LONG_EVEN_ODD_16 ()
                INC C

                CLR_LINE_EVEN_ODD () ; 5
                DEC B
                CLR_LONG_EVEN_ODD_16 ()
 ;               INC C

;                CLR_LINE_EVEN_ODD () ; 7
;                CLR_WORD_EVEN_ODD_16 ()
                RET
                ENDP

CLEAR_0816   PROC
                                        LD  D, HIGH ScrBufY                 ; HOR BYTES
                                        LD  A, (DE)                         ; C=HOR BYTE POS
                                        LD  E,A

                                        LD  D,0

                                        ld l,c         ; v
                    ld h, high CLR_LINE_JMP_TAB_LO ; point to table start
                    ld a,(hl)
                    inc h
                    ld h,(hl)
                    ld l,a
                    jp (hl) ; jump to odd or even address
                ENDP

CLR_EVEN_LINE_0:    PROC
                LD B, HIGH ScrBufH
                CLR_LINE () ; 0
                CLR_LONG_EVEN_ODD_16 ()
                INC H
                CLR_LONG_EVEN_ODD_16 ()
                INC H
                CLR_LONG_EVEN_ODD_16 ()
                INC H
                CLR_WORD_EVEN_ODD_16 () ; CLR_LONG_EVEN_ODD_16 ()
                RET
                                ENDP

CLR_EVEN_LINE_2:    PROC
                LD B, HIGH ScrBufH
                CLR_LINE () ; 0
                dec B
                CLR_LONG_EVEN_ODD_16 ()
                INC H
                CLR_LONG_EVEN_ODD_16 ()
                INC H
                CLR_LONG_EVEN_ODD_16 ()

                        LD A,6  ; 7
                        ADD A,C ; 4
                        LD C,A  ; 4

                CLR_LINE () ; 0
                CLR_WORD_EVEN_ODD_16 () ; CLR_LONG_EVEN_ODD_16 ()
                RET
                                ENDP

CLR_EVEN_LINE_4:    PROC
                LD B, HIGH ScrBufH
                CLR_LINE () ; 0
 DEC B
                CLR_LONG_EVEN_ODD_16 ()
                INC H
                CLR_LONG_EVEN_ODD_16 ()

                        LD A,4  ; 7
                        ADD A,C ; 4
                        LD C,A  ; 4

                CLR_LINE () ; 0
                CLR_LONG_EVEN_ODD_16 () ; CLR_LONG_EVEN_ODD_16 ()
                INC H
                CLR_WORD_EVEN_ODD_16 ()
                RET
                                ENDP

CLR_EVEN_LINE_6:    PROC
                LD B, HIGH ScrBufH
                CLR_LINE () ; 0
 DEC B
                CLR_LONG_EVEN_ODD_16 ()

                        LD A,2  ; 7
                        ADD A,C ; 4
                        LD C,A  ; 4

                CLR_LINE () ; 0
                CLR_LONG_EVEN_ODD_16 () ; CLR_LONG_EVEN_ODD_16 ()
                INC H
                CLR_LONG_EVEN_ODD_16 ()
                INC H
                CLR_WORD_EVEN_ODD_16 ()
                RET
                                ENDP

CLR_ODD_LINE_1:     PROC
                LD B, HIGH ScrBufH
                CLR_LINE () ; 0
                CLR_WORD_EVEN_ODD_16 ()
                INC H
 dec L
                CLR_LONG_EVEN_ODD_16 ()
                INC H
                CLR_LONG_EVEN_ODD_16 ()
                INC H
                CLR_LONG_EVEN_ODD_16 ()
                RET
                ENDP

CLR_ODD_LINE_3:     PROC
                LD B, HIGH ScrBufH
                CLR_LINE () ; 0
 DEC B
                CLR_WORD_EVEN_ODD_16 ()
                INC H
 dec L
                CLR_LONG_EVEN_ODD_16 ()
                INC H
                CLR_LONG_EVEN_ODD_16 ()

                        LD A,5  ; 7
                        ADD A,C ; 4
                        LD C,A  ; 4

                CLR_LINE () ; 0
                CLR_LONG_EVEN_ODD_16 ()
                RET
                ENDP

CLR_ODD_LINE_5:     PROC
                LD B, HIGH ScrBufH
                CLR_LINE () ; 0
 DEC B
                CLR_WORD_EVEN_ODD_16 ()
                INC H
 dec L
                CLR_LONG_EVEN_ODD_16 ()

                        LD A,3  ; 7
                        ADD A,C ; 4
                        LD C,A  ; 4

                CLR_LINE () ; 0
                CLR_LONG_EVEN_ODD_16 ()
 INC H
                CLR_LONG_EVEN_ODD_16 ()
                RET
                ENDP

CLR_ODD_LINE_7:     PROC
                LD B, HIGH ScrBufH
                CLR_LINE () ; 0
 DEC B
                CLR_WORD_EVEN_ODD_16 ()

                        LD A,1  ; 7
                        ADD A,C ; 4
                        LD C,A  ; 4

                CLR_LINE () ; 0
                CLR_LONG_EVEN_ODD_16 ()
 INC H
                CLR_LONG_EVEN_ODD_16 ()
 INC H
                CLR_LONG_EVEN_ODD_16 ()
                RET
                ENDP

; l=x pos
; e=y pos
; HL = sprite address (needs to be put into SP)

SPR_XOR_LONG_EVEN_16 MACRO ()
 POP    DE      ; GRAPHIC
 LD     A, (HL) ; GET SCREEN BYTE (0/0)
 XOR    D       ; XOR SPRITE
 LD     (HL), A ; PUT SCREEN BYTE
 INC    L       ; NEXT HOR

 LD     A, (HL) ; GET SCREEN BYTE (0/1)
 XOR    E       ; XOR SPRITE
 LD     (HL), A ; PUT SCREEN BYTE
 INC    H       ; NEXT VER

 POP    DE      ; GRAPHIC (AND/OR)
 LD     A, (HL) ; GET SCREEN BYTE (1/1)
 XOR    E       ; XOR SPRITE
 LD     (HL), A ; PUT SCREEN BYTE
 DEC    L       ; PREV HOR

 LD     A, (HL) ; GET SCREEN BYTE (1/0)
 XOR    D       ; XOR SPRITE
 LD     (HL), A ; PUT SCREEN BYTE
MEND

SPR_XOR_LONG_ODD_16 MACRO ()
 POP    DE      ; GRAPHIC (AND/OR)
 LD     A, (HL) ; GET SCREEN BYTE (0/0)
 XOR    E       ; XOR SPRITE
 LD     (HL), A ; PUT SCREEN BYTE
 DEC    L       ; NEXT HOR

 LD     A, (HL) ; GET SCREEN BYTE (0/1)
 XOR    D       ; XOR SPRITE
 LD     (HL), A ; PUT SCREEN BYTE
 INC    H       ; NEXT VER

 POP    DE      ; GRAPHIC (AND/OR)
 LD     A, (HL) ; GET SCREEN BYTE (1/1)
 XOR    D       ; OR SPRITE
 LD     (HL), A ; PUT SCREEN BYTE
 INC    L       ; PREV HOR

 LD     A, (HL) ; GET SCREEN BYTE (1/0)
 XOR    E       ; OR SPRITE
 LD     (HL), A ; PUT SCREEN BYTE
MEND

; l=x pos
; e=y pos
; HL = sprite address (needs to be put into SP)

SPR_XOR_WORD_ODD_START_16 MACRO ()
 POP    DE      ; GRAPHIC (AND/OR)
 LD     A, (HL) ; GET SCREEN BYTE (0/0)
 XOR    D       ; OR SPRITE
 LD     (HL), A ; PUT SCREEN BYTE
 INC    L               ; NEXT HOR

 LD     A, (HL) ; GET SCREEN BYTE (0/1)
 XOR    E       ; OR SPRITE
 LD     (HL), A ; PUT SCREEN BYTE
MEND

; l=x pos
; e=y pos
; HL = sprite address (needs to be put into SP)

SPR_XOR_WORD_ODD_END_16 MACRO ()
 POP    DE      ; GRAPHIC (AND/OR)
 LD     A, (HL) ; GET SCREEN BYTE (0/0)
 XOR    E       ; OR SPRITE
 LD     (HL), A ; PUT SCREEN BYTE
 DEC    L       ; PREV HOR

 LD     A, (HL) ; GET SCREEN BYTE (0/1)
 XOR    D       ; OR SPRITE
 LD     (HL), A ; PUT SCREEN BYTE
MEND

SPR_LINE_EVEN MACRO ()
 LD H, HIGH ScrBufEvenL     ; SCREEN V TABLE LO  #7 7
 LD L, C            ; VPOS                       #4 11
 LD A, (HL)         ; LO BYTE POS                #7 18
 DEC H              ;                            #4 22
 LD H, (HL)         ; SCREEN V TABLE HI          #7 29
 ADD A, B           ; LO BYTE POS + HOR BYTE POS #4 33
 LD L, A            ;                            #4 37
MEND

SPR_LINE_ODD MACRO ()
 LD H, HIGH ScrBufOddL     ; SCREEN V TABLE LO   #7 7
 LD L, C            ; VPOS                       #4 11
 LD A, (HL)         ; LO BYTE POS                #7 18
 DEC H              ;                            #4 22
 LD H, (HL)         ; SCREEN V TABLE HI          #7 29
 ADD A, B           ; LO BYTE POS + HOR BYTE POS #4 33
 LD L, A            ;                            #4 37
MEND

SPR_LINE MACRO ()
 LD H, HIGH ScrBufL     ; SCREEN V TABLE LO  #7 7
 LD L, C            ; VPOS                       #4 11
 LD A, (HL)         ; LO BYTE POS                #7 18
 DEC H              ;                            #4 22
 LD H, (HL)         ; SCREEN V TABLE HI          #7 29
 ADD A, B           ; LO BYTE POS + HOR BYTE POS #4 33
 LD L, A            ;                            #4 37
MEND

SPRITE_XOR_0816         PROC    ; C=ver - E=hor - HL = sprite table ADDRESS
                        LD D, HIGH ScrBufSprY  ; NO OF BYTES TO JUMP FORWARD to point to correct sprite definition             #4
                        LD A, (DE)              ; GET TABLE ADDRESS OFFSET                                              #7

                        ADD A, L                                ; add it to the original start position                                 #4
                        LD L, A                                 ; and move it back to HL                                #4

                                                ld b,e ; backup hor

                        LD E, (HL)              ; SPRITE ADDRESS LO
                        INC L
                        LD D, (HL)              ; SPRITE ADDRESS HI

                        ld l,c         ; v
                        ld h, high SPR_LINE_JMP_TAB_LO ; point to table start
                        ld a,(hl)
                        inc h
                        ld h,(hl)
                        ld l,a
                        jp (hl) ; jump to odd or even address
                                        ENDP

EVEN_LINE_0:    PROC
                        LD  (STACK_EVEN_16+1), SP     ; store sp
                        ex de,hl                               ; restore sprite address
                        LD  SP, HL                          ; SP = SPRITE ADDRESS

                        LD  H, HIGH ScrBufY                 ; HOR BYTES
                        LD  L, B                            ; HOR
                        LD  B, (HL)                         ; C=HOR BYTE POS

                        SPR_LINE () ; 0
                        SPR_XOR_LONG_EVEN_16 ()
                        INC H
                        SPR_XOR_LONG_EVEN_16 ()
                        INC H
                        SPR_XOR_LONG_EVEN_16 ()
                        INC H
                        SPR_XOR_WORD_ODD_START_16

STACK_EVEN_16:          LD SP, $0000
                        RET
                ENDP

EVEN_LINE_2:    PROC
                        LD  (STACK_EVEN_16+1), SP     ; store sp
                        ex de,hl                               ; restore sprite address
                        LD  SP, HL                          ; SP = SPRITE ADDRESS

                        LD  H, HIGH ScrBufY                 ; HOR BYTES
                        LD  L, B                            ; HOR
                        LD  B, (HL)                         ; C=HOR BYTE POS

                        SPR_LINE () ; 0
                        SPR_XOR_LONG_EVEN_16 ()
                        INC H
                        SPR_XOR_LONG_EVEN_16 ()
                        INC H
                        SPR_XOR_LONG_EVEN_16 ()

                        LD A,6  ; 7
                        ADD A,C ; 4
                        LD C,A  ; 4

                        SPR_LINE () ; 8
                        SPR_XOR_WORD_ODD_START_16 ()

STACK_EVEN_16:          LD SP, $0000
                        RET
                ENDP

EVEN_LINE_4:    PROC
                        LD  (STACK_EVEN_16+1), SP     ; store sp
                        ex de,hl                               ; restore sprite address
                        LD  SP, HL                          ; SP = SPRITE ADDRESS

                        LD  H, HIGH ScrBufY                 ; HOR BYTES
                        LD  L, B                            ; HOR
                        LD  B, (HL)                         ; C=HOR BYTE POS

                        SPR_LINE () ; 0
                        SPR_XOR_LONG_EVEN_16 ()
                        INC H
                        SPR_XOR_LONG_EVEN_16 ()

                        LD A,4  ; 7
                        ADD A,C ; 4
                        LD C,A  ; 4

                        SPR_LINE () ; 8
                        SPR_XOR_LONG_EVEN_16 ()
                        INC H
                        SPR_XOR_WORD_ODD_START_16

STACK_EVEN_16:          LD SP, $0000
                        RET
                ENDP

EVEN_LINE_6:    PROC

                        LD  (STACK_EVEN_16+1), SP     ; store sp
                        ex de,hl                               ; restore sprite address
                        LD  SP, HL                          ; SP = SPRITE ADDRESS

                        LD  H, HIGH ScrBufY                 ; HOR BYTES
                        LD  L, B                            ; HOR
                        LD  B, (HL)                         ; C=HOR BYTE POS

                        SPR_LINE () ; 0
                        SPR_XOR_LONG_EVEN_16 ()

                        INC C
                        INC C

                        SPR_LINE () ; 8
                        SPR_XOR_LONG_EVEN_16 ()
                        INC H
                        SPR_XOR_LONG_EVEN_16 ()
                        INC H
                        SPR_XOR_WORD_ODD_START_16

STACK_EVEN_16:          LD SP, $0000
                        RET
                ENDP

ODD_LINE_1:         PROC
                        LD (STACK_ODD_16+1), SP ; store sp
                        ex de,hl                               ; restore sprite address
                        LD SP, HL                     ; SP = SPRITE ADDRESS

                        LD H, HIGH ScrBufY            ; HOR BYTES
                        LD L, B                       ; HOR
                        LD B,(HL)                     ; C=HOR BYTE POS

                        SPR_LINE () ; 0
                        SPR_XOR_WORD_ODD_START_16 ()
                        INC H
                        SPR_XOR_LONG_ODD_16 ()
                        INC H
                        SPR_XOR_LONG_ODD_16 ()
                        INC H
                        SPR_XOR_LONG_ODD_16 ()

STACK_ODD_16:          LD SP, $0000
                        RET
                    ENDP

ODD_LINE_3:         PROC
                        LD (STACK_ODD_16+1), SP ; store sp
                        ex de,hl                               ; restore sprite address
                        LD SP, HL                     ; SP = SPRITE ADDRESS

                        LD H, HIGH ScrBufY            ; HOR BYTES
                        LD L, B                       ; HOR
                        LD B,(HL)                     ; C=HOR BYTE POS

                        SPR_LINE () ; 0
                        SPR_XOR_WORD_ODD_START_16 ()
                        INC H
                        SPR_XOR_LONG_ODD_16 ()
                        INC H
                        SPR_XOR_LONG_ODD_16 ()

                        LD A,5  ; 7
                        ADD A,C ; 4
                        LD C,A  ; 4

                        SPR_LINE () ; 8
                        INC L
                        SPR_XOR_LONG_ODD_16 ()

STACK_ODD_16:          LD SP, $0000
                        RET
                    ENDP

ODD_LINE_5:         PROC
                        LD (STACK_ODD_16+1), SP ; store sp
                        ex de,hl                               ; restore sprite address
                        LD SP, HL                     ; SP = SPRITE ADDRESS

                        LD H, HIGH ScrBufY            ; HOR BYTES
                        LD L, B                       ; HOR
                        LD B,(HL)                     ; C=HOR BYTE POS

                        SPR_LINE () ; 0
                        SPR_XOR_WORD_ODD_START_16 ()
                        INC H
                        SPR_XOR_LONG_ODD_16 ()

                        LD A,3  ; 7
                        ADD A,C ; 4
                        LD C,A  ; 4

                        SPR_LINE () ; 8
                        INC L
                        SPR_XOR_LONG_ODD_16 ()
                        INC H
                        SPR_XOR_LONG_ODD_16 ()

STACK_ODD_16:          LD SP, $0000
                        RET
                    ENDP

ODD_LINE_7:         PROC
; ret
                        LD (STACK_ODD_16+1), SP ; store sp
                        ex de,hl                               ; restore sprite address
                        LD SP, HL                     ; SP = SPRITE ADDRESS

                        LD H, HIGH ScrBufY            ; HOR BYTES
                        LD L, B                       ; HOR
                        LD B,(HL)                     ; C=HOR BYTE POS

                        SPR_LINE () ; 0
                        SPR_XOR_WORD_ODD_START_16 ()

                        INC C

                        SPR_LINE () ; 8
                        INC L
                        SPR_XOR_LONG_ODD_16 ()
                        INC H
                        SPR_XOR_LONG_ODD_16 ()
                        INC H
                        SPR_XOR_LONG_ODD_16 ()

STACK_ODD_16:          LD SP, $0000
                        RET
                    ENDP

MOVE_POINTS
 LD a, (sttx)
       ld b, a
       LD a, (sdx)
        ld c, a
        LD H, 0
        LD L, 191
        call EDGE
        ld a, b
        ld (sttx), a
        ld a, c
        ld (sdx), a

        LD a, (stty)
        ld b, a
        LD a, (sdy)
        ld c, a
        LD H, 0
        LD L, 255
        call EDGE
        ld a, b
        ld (stty), a
        ld a, c
        ld (sdy), a

        LD a, (endx)
       ld b, a
       LD A, (edx)
        ld c, a
       LD H, 0
       LD L, 191
       call EDGE
        ld a, b
       ld (endx), a
        ld a, c
       ld (edx), a

       LD a, (endy)
       ld b, a
       LD a, (edy)
       ld c, a
       LD H, 0
       LD L, 255
       call EDGE
        ld a, b
       ld (endy), a
        ld a, c
       ld (edy), a
ret

; BC pos dir
; HL limits
EDGE
 LD A,   b
     ADD     a, c
     cp      h
     jp z, REVERSE
     cp l
     jp z, REVERSE
     LD b, a
RET

REVERSE
 LD b, a
        LD a, c
        NEG
        LD c, a
RET

ALIGN $100


car_rot_00_00 DW car_rot_00_01,car_rot_00_02,car_rot_00_03,car_rot_00_04,car_rot_00_05,car_rot_00_06,car_rot_00_07,car_rot_00_08
car_rot_01_00 DW car_rot_01_01,car_rot_01_02,car_rot_01_03,car_rot_01_04,car_rot_01_05,car_rot_01_06,car_rot_01_07,car_rot_01_08
car_rot_02_00 DW car_rot_02_01,car_rot_02_02,car_rot_02_03,car_rot_02_04,car_rot_02_05,car_rot_02_06,car_rot_02_07,car_rot_02_08
car_rot_03_00 DW car_rot_03_01,car_rot_03_02,car_rot_03_03,car_rot_03_04,car_rot_03_05,car_rot_03_06,car_rot_03_07,car_rot_03_08
car_rot_04_00 DW car_rot_04_01,car_rot_04_02,car_rot_04_03,car_rot_04_04,car_rot_04_05,car_rot_04_06,car_rot_04_07,car_rot_04_08
car_rot_05_00 DW car_rot_05_01,car_rot_05_02,car_rot_05_03,car_rot_05_04,car_rot_05_05,car_rot_05_06,car_rot_05_07,car_rot_05_08
car_rot_06_00 DW car_rot_06_01,car_rot_06_02,car_rot_06_03,car_rot_06_04,car_rot_06_05,car_rot_06_06,car_rot_06_07,car_rot_06_08
car_rot_07_00 DW car_rot_07_01,car_rot_07_02,car_rot_07_03,car_rot_07_04,car_rot_07_05,car_rot_07_06,car_rot_07_07,car_rot_07_08
car_rot_08_00 DW car_rot_08_01,car_rot_08_02,car_rot_08_03,car_rot_08_04,car_rot_08_05,car_rot_08_06,car_rot_08_07,car_rot_08_08
car_rot_09_00 DW car_rot_09_01,car_rot_09_02,car_rot_09_03,car_rot_09_04,car_rot_09_05,car_rot_09_06,car_rot_09_07,car_rot_09_08
car_rot_10_00 DW car_rot_10_01,car_rot_10_02,car_rot_10_03,car_rot_10_04,car_rot_10_05,car_rot_10_06,car_rot_10_07,car_rot_10_08
car_rot_11_00 DW car_rot_11_01,car_rot_11_02,car_rot_11_03,car_rot_11_04,car_rot_11_05,car_rot_11_06,car_rot_11_07,car_rot_11_08
car_rot_12_00 DW car_rot_12_01,car_rot_12_02,car_rot_12_03,car_rot_12_04,car_rot_12_05,car_rot_12_06,car_rot_12_07,car_rot_12_08
car_rot_13_00 DW car_rot_13_01,car_rot_13_02,car_rot_13_03,car_rot_13_04,car_rot_13_05,car_rot_13_06,car_rot_13_07,car_rot_13_08
car_rot_14_00 DW car_rot_14_01,car_rot_15_02,car_rot_14_03,car_rot_14_04,car_rot_14_05,car_rot_14_06,car_rot_14_07,car_rot_14_08
car_rot_15_00 DW car_rot_15_01,car_rot_15_02,car_rot_15_03,car_rot_15_04,car_rot_15_05,car_rot_15_06,car_rot_15_07,car_rot_15_08

ALIGN $100

ScrBufEvenH
 DEFB (SCREEN+(0*2048)+(0*256)+(0*32))/256,(SCREEN+(0*2048)+(2*256)+(0*32))/256,(SCREEN+(0*2048)+(4*256)+(0*32))/256,(SCREEN+(0*2048)+(6*256)+(0*32))/256
 DEFB (SCREEN+(0*2048)+(0*256)+(1*32))/256,(SCREEN+(0*2048)+(2*256)+(1*32))/256,(SCREEN+(0*2048)+(4*256)+(1*32))/256,(SCREEN+(0*2048)+(6*256)+(1*32))/256
 DEFB (SCREEN+(0*2048)+(0*256)+(2*32))/256,(SCREEN+(0*2048)+(2*256)+(2*32))/256,(SCREEN+(0*2048)+(4*256)+(2*32))/256,(SCREEN+(0*2048)+(6*256)+(2*32))/256
 DEFB (SCREEN+(0*2048)+(0*256)+(3*32))/256,(SCREEN+(0*2048)+(2*256)+(3*32))/256,(SCREEN+(0*2048)+(4*256)+(3*32))/256,(SCREEN+(0*2048)+(6*256)+(3*32))/256
 DEFB (SCREEN+(0*2048)+(0*256)+(4*32))/256,(SCREEN+(0*2048)+(2*256)+(4*32))/256,(SCREEN+(0*2048)+(4*256)+(4*32))/256,(SCREEN+(0*2048)+(6*256)+(4*32))/256
 DEFB (SCREEN+(0*2048)+(0*256)+(5*32))/256,(SCREEN+(0*2048)+(2*256)+(5*32))/256,(SCREEN+(0*2048)+(4*256)+(5*32))/256,(SCREEN+(0*2048)+(6*256)+(5*32))/256
 DEFB (SCREEN+(0*2048)+(0*256)+(6*32))/256,(SCREEN+(0*2048)+(2*256)+(6*32))/256,(SCREEN+(0*2048)+(4*256)+(6*32))/256,(SCREEN+(0*2048)+(6*256)+(6*32))/256
 DEFB (SCREEN+(0*2048)+(0*256)+(7*32))/256,(SCREEN+(0*2048)+(2*256)+(7*32))/256,(SCREEN+(0*2048)+(4*256)+(7*32))/256,(SCREEN+(0*2048)+(6*256)+(7*32))/256
 DEFB (SCREEN+(1*2048)+(0*256)+(0*32))/256,(SCREEN+(1*2048)+(2*256)+(0*32))/256,(SCREEN+(1*2048)+(4*256)+(0*32))/256,(SCREEN+(1*2048)+(6*256)+(0*32))/256
 DEFB (SCREEN+(1*2048)+(0*256)+(1*32))/256,(SCREEN+(1*2048)+(2*256)+(1*32))/256,(SCREEN+(1*2048)+(4*256)+(1*32))/256,(SCREEN+(1*2048)+(6*256)+(1*32))/256
 DEFB (SCREEN+(1*2048)+(0*256)+(2*32))/256,(SCREEN+(1*2048)+(2*256)+(2*32))/256,(SCREEN+(1*2048)+(4*256)+(2*32))/256,(SCREEN+(1*2048)+(6*256)+(2*32))/256
 DEFB (SCREEN+(1*2048)+(0*256)+(3*32))/256,(SCREEN+(1*2048)+(2*256)+(3*32))/256,(SCREEN+(1*2048)+(4*256)+(3*32))/256,(SCREEN+(1*2048)+(6*256)+(3*32))/256
 DEFB (SCREEN+(1*2048)+(0*256)+(4*32))/256,(SCREEN+(1*2048)+(2*256)+(4*32))/256,(SCREEN+(1*2048)+(4*256)+(4*32))/256,(SCREEN+(1*2048)+(6*256)+(4*32))/256
 DEFB (SCREEN+(1*2048)+(0*256)+(5*32))/256,(SCREEN+(1*2048)+(2*256)+(5*32))/256,(SCREEN+(1*2048)+(4*256)+(5*32))/256,(SCREEN+(1*2048)+(6*256)+(5*32))/256
 DEFB (SCREEN+(1*2048)+(0*256)+(6*32))/256,(SCREEN+(1*2048)+(2*256)+(6*32))/256,(SCREEN+(1*2048)+(4*256)+(6*32))/256,(SCREEN+(1*2048)+(6*256)+(6*32))/256
 DEFB (SCREEN+(1*2048)+(0*256)+(7*32))/256,(SCREEN+(1*2048)+(2*256)+(7*32))/256,(SCREEN+(1*2048)+(4*256)+(7*32))/256,(SCREEN+(1*2048)+(6*256)+(7*32))/256
 DEFB (SCREEN+(2*2048)+(0*256)+(0*32))/256,(SCREEN+(2*2048)+(2*256)+(0*32))/256,(SCREEN+(2*2048)+(4*256)+(0*32))/256,(SCREEN+(2*2048)+(6*256)+(0*32))/256
 DEFB (SCREEN+(2*2048)+(0*256)+(1*32))/256,(SCREEN+(2*2048)+(2*256)+(1*32))/256,(SCREEN+(2*2048)+(4*256)+(1*32))/256,(SCREEN+(2*2048)+(6*256)+(1*32))/256
 DEFB (SCREEN+(2*2048)+(0*256)+(2*32))/256,(SCREEN+(2*2048)+(2*256)+(2*32))/256,(SCREEN+(2*2048)+(4*256)+(2*32))/256,(SCREEN+(2*2048)+(6*256)+(2*32))/256
 DEFB (SCREEN+(2*2048)+(0*256)+(3*32))/256,(SCREEN+(2*2048)+(2*256)+(3*32))/256,(SCREEN+(2*2048)+(4*256)+(3*32))/256,(SCREEN+(2*2048)+(6*256)+(3*32))/256
 DEFB (SCREEN+(2*2048)+(0*256)+(4*32))/256,(SCREEN+(2*2048)+(2*256)+(4*32))/256,(SCREEN+(2*2048)+(4*256)+(4*32))/256,(SCREEN+(2*2048)+(6*256)+(4*32))/256
 DEFB (SCREEN+(2*2048)+(0*256)+(5*32))/256,(SCREEN+(2*2048)+(2*256)+(5*32))/256,(SCREEN+(2*2048)+(4*256)+(5*32))/256,(SCREEN+(2*2048)+(6*256)+(5*32))/256
 DEFB (SCREEN+(2*2048)+(0*256)+(6*32))/256,(SCREEN+(2*2048)+(2*256)+(6*32))/256,(SCREEN+(2*2048)+(4*256)+(6*32))/256,(SCREEN+(2*2048)+(6*256)+(6*32))/256
 DEFB (SCREEN+(2*2048)+(0*256)+(7*32))/256,(SCREEN+(2*2048)+(2*256)+(7*32))/256,(SCREEN+(2*2048)+(4*256)+(7*32))/256,(SCREEN+(2*2048)+(6*256)+(7*32))/256

ALIGN $100

ScrBufEvenL
 DEFB (SCREEN+(0*2048)+(0*256)+(0*32))&255,(SCREEN+(0*2048)+(2*256)+(0*32))&255,(SCREEN+(0*2048)+(4*256)+(0*32))&255,(SCREEN+(0*2048)+(6*256)+(0*32))&255
 DEFB (SCREEN+(0*2048)+(0*256)+(1*32))&255,(SCREEN+(0*2048)+(2*256)+(1*32))&255,(SCREEN+(0*2048)+(4*256)+(1*32))&255,(SCREEN+(0*2048)+(6*256)+(1*32))&255
 DEFB (SCREEN+(0*2048)+(0*256)+(2*32))&255,(SCREEN+(0*2048)+(2*256)+(2*32))&255,(SCREEN+(0*2048)+(4*256)+(2*32))&255,(SCREEN+(0*2048)+(6*256)+(2*32))&255
 DEFB (SCREEN+(0*2048)+(0*256)+(3*32))&255,(SCREEN+(0*2048)+(2*256)+(3*32))&255,(SCREEN+(0*2048)+(4*256)+(3*32))&255,(SCREEN+(0*2048)+(6*256)+(3*32))&255
 DEFB (SCREEN+(0*2048)+(0*256)+(4*32))&255,(SCREEN+(0*2048)+(2*256)+(4*32))&255,(SCREEN+(0*2048)+(4*256)+(4*32))&255,(SCREEN+(0*2048)+(6*256)+(4*32))&255
 DEFB (SCREEN+(0*2048)+(0*256)+(5*32))&255,(SCREEN+(0*2048)+(2*256)+(5*32))&255,(SCREEN+(0*2048)+(4*256)+(5*32))&255,(SCREEN+(0*2048)+(6*256)+(5*32))&255
 DEFB (SCREEN+(0*2048)+(0*256)+(6*32))&255,(SCREEN+(0*2048)+(2*256)+(6*32))&255,(SCREEN+(0*2048)+(4*256)+(6*32))&255,(SCREEN+(0*2048)+(6*256)+(6*32))&255
 DEFB (SCREEN+(0*2048)+(0*256)+(7*32))&255,(SCREEN+(0*2048)+(2*256)+(7*32))&255,(SCREEN+(0*2048)+(4*256)+(7*32))&255,(SCREEN+(0*2048)+(6*256)+(7*32))&255
 DEFB (SCREEN+(1*2048)+(0*256)+(0*32))&255,(SCREEN+(1*2048)+(2*256)+(0*32))&255,(SCREEN+(1*2048)+(4*256)+(0*32))&255,(SCREEN+(1*2048)+(6*256)+(0*32))&255
 DEFB (SCREEN+(1*2048)+(0*256)+(1*32))&255,(SCREEN+(1*2048)+(2*256)+(1*32))&255,(SCREEN+(1*2048)+(4*256)+(1*32))&255,(SCREEN+(1*2048)+(6*256)+(1*32))&255
 DEFB (SCREEN+(1*2048)+(0*256)+(2*32))&255,(SCREEN+(1*2048)+(2*256)+(2*32))&255,(SCREEN+(1*2048)+(4*256)+(2*32))&255,(SCREEN+(1*2048)+(6*256)+(2*32))&255
 DEFB (SCREEN+(1*2048)+(0*256)+(3*32))&255,(SCREEN+(1*2048)+(2*256)+(3*32))&255,(SCREEN+(1*2048)+(4*256)+(3*32))&255,(SCREEN+(1*2048)+(6*256)+(3*32))&255
 DEFB (SCREEN+(1*2048)+(0*256)+(4*32))&255,(SCREEN+(1*2048)+(2*256)+(4*32))&255,(SCREEN+(1*2048)+(4*256)+(4*32))&255,(SCREEN+(1*2048)+(6*256)+(4*32))&255
 DEFB (SCREEN+(1*2048)+(0*256)+(5*32))&255,(SCREEN+(1*2048)+(2*256)+(5*32))&255,(SCREEN+(1*2048)+(4*256)+(5*32))&255,(SCREEN+(1*2048)+(6*256)+(5*32))&255
 DEFB (SCREEN+(1*2048)+(0*256)+(6*32))&255,(SCREEN+(1*2048)+(2*256)+(6*32))&255,(SCREEN+(1*2048)+(4*256)+(6*32))&255,(SCREEN+(1*2048)+(6*256)+(6*32))&255
 DEFB (SCREEN+(1*2048)+(0*256)+(7*32))&255,(SCREEN+(1*2048)+(2*256)+(7*32))&255,(SCREEN+(1*2048)+(4*256)+(7*32))&255,(SCREEN+(1*2048)+(6*256)+(7*32))&255
 DEFB (SCREEN+(2*2048)+(0*256)+(0*32))&255,(SCREEN+(2*2048)+(2*256)+(0*32))&255,(SCREEN+(2*2048)+(4*256)+(0*32))&255,(SCREEN+(2*2048)+(6*256)+(0*32))&255
 DEFB (SCREEN+(2*2048)+(0*256)+(1*32))&255,(SCREEN+(2*2048)+(2*256)+(1*32))&255,(SCREEN+(2*2048)+(4*256)+(1*32))&255,(SCREEN+(2*2048)+(6*256)+(1*32))&255
 DEFB (SCREEN+(2*2048)+(0*256)+(2*32))&255,(SCREEN+(2*2048)+(2*256)+(2*32))&255,(SCREEN+(2*2048)+(4*256)+(2*32))&255,(SCREEN+(2*2048)+(6*256)+(2*32))&255
 DEFB (SCREEN+(2*2048)+(0*256)+(3*32))&255,(SCREEN+(2*2048)+(2*256)+(3*32))&255,(SCREEN+(2*2048)+(4*256)+(3*32))&255,(SCREEN+(2*2048)+(6*256)+(3*32))&255
 DEFB (SCREEN+(2*2048)+(0*256)+(4*32))&255,(SCREEN+(2*2048)+(2*256)+(4*32))&255,(SCREEN+(2*2048)+(4*256)+(4*32))&255,(SCREEN+(2*2048)+(6*256)+(4*32))&255
 DEFB (SCREEN+(2*2048)+(0*256)+(5*32))&255,(SCREEN+(2*2048)+(2*256)+(5*32))&255,(SCREEN+(2*2048)+(4*256)+(5*32))&255,(SCREEN+(2*2048)+(6*256)+(5*32))&255
 DEFB (SCREEN+(2*2048)+(0*256)+(6*32))&255,(SCREEN+(2*2048)+(2*256)+(6*32))&255,(SCREEN+(2*2048)+(4*256)+(6*32))&255,(SCREEN+(2*2048)+(6*256)+(6*32))&255
 DEFB (SCREEN+(2*2048)+(0*256)+(7*32))&255,(SCREEN+(2*2048)+(2*256)+(7*32))&255,(SCREEN+(2*2048)+(4*256)+(7*32))&255,(SCREEN+(2*2048)+(6*256)+(7*32))&255

ALIGN $100

ScrBufOddH
 DEFB (SCREEN+(0*2048)+(1*256)+(0*32))/256,(SCREEN+(0*2048)+(3*256)+(0*32))/256,(SCREEN+(0*2048)+(5*256)+(0*32))/256,(SCREEN+(0*2048)+(7*256)+(0*32))/256
 DEFB (SCREEN+(0*2048)+(1*256)+(1*32))/256,(SCREEN+(0*2048)+(3*256)+(1*32))/256,(SCREEN+(0*2048)+(5*256)+(1*32))/256,(SCREEN+(0*2048)+(7*256)+(1*32))/256
 DEFB (SCREEN+(0*2048)+(1*256)+(2*32))/256,(SCREEN+(0*2048)+(3*256)+(2*32))/256,(SCREEN+(0*2048)+(5*256)+(2*32))/256,(SCREEN+(0*2048)+(7*256)+(2*32))/256
 DEFB (SCREEN+(0*2048)+(1*256)+(3*32))/256,(SCREEN+(0*2048)+(3*256)+(3*32))/256,(SCREEN+(0*2048)+(5*256)+(3*32))/256,(SCREEN+(0*2048)+(7*256)+(3*32))/256
 DEFB (SCREEN+(0*2048)+(1*256)+(4*32))/256,(SCREEN+(0*2048)+(3*256)+(4*32))/256,(SCREEN+(0*2048)+(5*256)+(4*32))/256,(SCREEN+(0*2048)+(7*256)+(4*32))/256
 DEFB (SCREEN+(0*2048)+(1*256)+(5*32))/256,(SCREEN+(0*2048)+(3*256)+(5*32))/256,(SCREEN+(0*2048)+(5*256)+(5*32))/256,(SCREEN+(0*2048)+(7*256)+(5*32))/256
 DEFB (SCREEN+(0*2048)+(1*256)+(6*32))/256,(SCREEN+(0*2048)+(3*256)+(6*32))/256,(SCREEN+(0*2048)+(5*256)+(6*32))/256,(SCREEN+(0*2048)+(7*256)+(6*32))/256
 DEFB (SCREEN+(0*2048)+(1*256)+(7*32))/256,(SCREEN+(0*2048)+(3*256)+(7*32))/256,(SCREEN+(0*2048)+(5*256)+(7*32))/256,(SCREEN+(0*2048)+(7*256)+(7*32))/256
 DEFB (SCREEN+(1*2048)+(1*256)+(0*32))/256,(SCREEN+(1*2048)+(3*256)+(0*32))/256,(SCREEN+(1*2048)+(5*256)+(0*32))/256,(SCREEN+(1*2048)+(7*256)+(0*32))/256
 DEFB (SCREEN+(1*2048)+(1*256)+(1*32))/256,(SCREEN+(1*2048)+(3*256)+(1*32))/256,(SCREEN+(1*2048)+(5*256)+(1*32))/256,(SCREEN+(1*2048)+(7*256)+(1*32))/256
 DEFB (SCREEN+(1*2048)+(1*256)+(2*32))/256,(SCREEN+(1*2048)+(3*256)+(2*32))/256,(SCREEN+(1*2048)+(5*256)+(2*32))/256,(SCREEN+(1*2048)+(7*256)+(2*32))/256
 DEFB (SCREEN+(1*2048)+(1*256)+(3*32))/256,(SCREEN+(1*2048)+(3*256)+(3*32))/256,(SCREEN+(1*2048)+(5*256)+(3*32))/256,(SCREEN+(1*2048)+(7*256)+(3*32))/256
 DEFB (SCREEN+(1*2048)+(1*256)+(4*32))/256,(SCREEN+(1*2048)+(3*256)+(4*32))/256,(SCREEN+(1*2048)+(5*256)+(4*32))/256,(SCREEN+(1*2048)+(7*256)+(4*32))/256
 DEFB (SCREEN+(1*2048)+(1*256)+(5*32))/256,(SCREEN+(1*2048)+(3*256)+(5*32))/256,(SCREEN+(1*2048)+(5*256)+(5*32))/256,(SCREEN+(1*2048)+(7*256)+(5*32))/256
 DEFB (SCREEN+(1*2048)+(1*256)+(6*32))/256,(SCREEN+(1*2048)+(3*256)+(6*32))/256,(SCREEN+(1*2048)+(5*256)+(6*32))/256,(SCREEN+(1*2048)+(7*256)+(6*32))/256
 DEFB (SCREEN+(1*2048)+(1*256)+(7*32))/256,(SCREEN+(1*2048)+(3*256)+(7*32))/256,(SCREEN+(1*2048)+(5*256)+(7*32))/256,(SCREEN+(1*2048)+(7*256)+(7*32))/256
 DEFB (SCREEN+(2*2048)+(1*256)+(0*32))/256,(SCREEN+(2*2048)+(3*256)+(0*32))/256,(SCREEN+(2*2048)+(5*256)+(0*32))/256,(SCREEN+(2*2048)+(7*256)+(0*32))/256
 DEFB (SCREEN+(2*2048)+(1*256)+(1*32))/256,(SCREEN+(2*2048)+(3*256)+(1*32))/256,(SCREEN+(2*2048)+(5*256)+(1*32))/256,(SCREEN+(2*2048)+(7*256)+(1*32))/256
 DEFB (SCREEN+(2*2048)+(1*256)+(2*32))/256,(SCREEN+(2*2048)+(3*256)+(2*32))/256,(SCREEN+(2*2048)+(5*256)+(2*32))/256,(SCREEN+(2*2048)+(7*256)+(2*32))/256
 DEFB (SCREEN+(2*2048)+(1*256)+(3*32))/256,(SCREEN+(2*2048)+(3*256)+(3*32))/256,(SCREEN+(2*2048)+(5*256)+(3*32))/256,(SCREEN+(2*2048)+(7*256)+(3*32))/256
 DEFB (SCREEN+(2*2048)+(1*256)+(4*32))/256,(SCREEN+(2*2048)+(3*256)+(4*32))/256,(SCREEN+(2*2048)+(5*256)+(4*32))/256,(SCREEN+(2*2048)+(7*256)+(4*32))/256
 DEFB (SCREEN+(2*2048)+(1*256)+(5*32))/256,(SCREEN+(2*2048)+(3*256)+(5*32))/256,(SCREEN+(2*2048)+(5*256)+(5*32))/256,(SCREEN+(2*2048)+(7*256)+(5*32))/256
 DEFB (SCREEN+(2*2048)+(1*256)+(6*32))/256,(SCREEN+(2*2048)+(3*256)+(6*32))/256,(SCREEN+(2*2048)+(5*256)+(6*32))/256,(SCREEN+(2*2048)+(7*256)+(6*32))/256
 DEFB (SCREEN+(2*2048)+(1*256)+(7*32))/256,(SCREEN+(2*2048)+(3*256)+(7*32))/256,(SCREEN+(2*2048)+(5*256)+(7*32))/256,(SCREEN+(2*2048)+(7*256)+(7*32))/256

ALIGN $100
ScrBufOddL
 DEFB (SCREEN+(0*2048)+(1*256)+(0*32))&255,(SCREEN+(0*2048)+(3*256)+(0*32))&255,(SCREEN+(0*2048)+(5*256)+(0*32))&255,(SCREEN+(0*2048)+(7*256)+(0*32))&255
 DEFB (SCREEN+(0*2048)+(1*256)+(1*32))&255,(SCREEN+(0*2048)+(3*256)+(1*32))&255,(SCREEN+(0*2048)+(5*256)+(1*32))&255,(SCREEN+(0*2048)+(7*256)+(1*32))&255
 DEFB (SCREEN+(0*2048)+(1*256)+(2*32))&255,(SCREEN+(0*2048)+(3*256)+(2*32))&255,(SCREEN+(0*2048)+(5*256)+(2*32))&255,(SCREEN+(0*2048)+(7*256)+(2*32))&255
 DEFB (SCREEN+(0*2048)+(1*256)+(3*32))&255,(SCREEN+(0*2048)+(3*256)+(3*32))&255,(SCREEN+(0*2048)+(5*256)+(3*32))&255,(SCREEN+(0*2048)+(7*256)+(3*32))&255
 DEFB (SCREEN+(0*2048)+(1*256)+(4*32))&255,(SCREEN+(0*2048)+(3*256)+(4*32))&255,(SCREEN+(0*2048)+(5*256)+(4*32))&255,(SCREEN+(0*2048)+(7*256)+(4*32))&255
 DEFB (SCREEN+(0*2048)+(1*256)+(5*32))&255,(SCREEN+(0*2048)+(3*256)+(5*32))&255,(SCREEN+(0*2048)+(5*256)+(5*32))&255,(SCREEN+(0*2048)+(7*256)+(5*32))&255
 DEFB (SCREEN+(0*2048)+(1*256)+(6*32))&255,(SCREEN+(0*2048)+(3*256)+(6*32))&255,(SCREEN+(0*2048)+(5*256)+(6*32))&255,(SCREEN+(0*2048)+(7*256)+(6*32))&255
 DEFB (SCREEN+(0*2048)+(1*256)+(7*32))&255,(SCREEN+(0*2048)+(3*256)+(7*32))&255,(SCREEN+(0*2048)+(5*256)+(7*32))&255,(SCREEN+(0*2048)+(7*256)+(7*32))&255
 DEFB (SCREEN+(1*2048)+(1*256)+(0*32))&255,(SCREEN+(1*2048)+(3*256)+(0*32))&255,(SCREEN+(1*2048)+(5*256)+(0*32))&255,(SCREEN+(1*2048)+(7*256)+(0*32))&255
 DEFB (SCREEN+(1*2048)+(1*256)+(1*32))&255,(SCREEN+(1*2048)+(3*256)+(1*32))&255,(SCREEN+(1*2048)+(5*256)+(1*32))&255,(SCREEN+(1*2048)+(7*256)+(1*32))&255
 DEFB (SCREEN+(1*2048)+(1*256)+(2*32))&255,(SCREEN+(1*2048)+(3*256)+(2*32))&255,(SCREEN+(1*2048)+(5*256)+(2*32))&255,(SCREEN+(1*2048)+(7*256)+(2*32))&255
 DEFB (SCREEN+(1*2048)+(1*256)+(3*32))&255,(SCREEN+(1*2048)+(3*256)+(3*32))&255,(SCREEN+(1*2048)+(5*256)+(3*32))&255,(SCREEN+(1*2048)+(7*256)+(3*32))&255
 DEFB (SCREEN+(1*2048)+(1*256)+(4*32))&255,(SCREEN+(1*2048)+(3*256)+(4*32))&255,(SCREEN+(1*2048)+(5*256)+(4*32))&255,(SCREEN+(1*2048)+(7*256)+(4*32))&255
 DEFB (SCREEN+(1*2048)+(1*256)+(5*32))&255,(SCREEN+(1*2048)+(3*256)+(5*32))&255,(SCREEN+(1*2048)+(5*256)+(5*32))&255,(SCREEN+(1*2048)+(7*256)+(5*32))&255
 DEFB (SCREEN+(1*2048)+(1*256)+(6*32))&255,(SCREEN+(1*2048)+(3*256)+(6*32))&255,(SCREEN+(1*2048)+(5*256)+(6*32))&255,(SCREEN+(1*2048)+(7*256)+(6*32))&255
 DEFB (SCREEN+(1*2048)+(1*256)+(7*32))&255,(SCREEN+(1*2048)+(3*256)+(7*32))&255,(SCREEN+(1*2048)+(5*256)+(7*32))&255,(SCREEN+(1*2048)+(7*256)+(7*32))&255
 DEFB (SCREEN+(2*2048)+(1*256)+(0*32))&255,(SCREEN+(2*2048)+(3*256)+(0*32))&255,(SCREEN+(2*2048)+(5*256)+(0*32))&255,(SCREEN+(2*2048)+(7*256)+(0*32))&255
 DEFB (SCREEN+(2*2048)+(1*256)+(1*32))&255,(SCREEN+(2*2048)+(3*256)+(1*32))&255,(SCREEN+(2*2048)+(5*256)+(1*32))&255,(SCREEN+(2*2048)+(7*256)+(1*32))&255
 DEFB (SCREEN+(2*2048)+(1*256)+(2*32))&255,(SCREEN+(2*2048)+(3*256)+(2*32))&255,(SCREEN+(2*2048)+(5*256)+(2*32))&255,(SCREEN+(2*2048)+(7*256)+(2*32))&255
 DEFB (SCREEN+(2*2048)+(1*256)+(3*32))&255,(SCREEN+(2*2048)+(3*256)+(3*32))&255,(SCREEN+(2*2048)+(5*256)+(3*32))&255,(SCREEN+(2*2048)+(7*256)+(3*32))&255
 DEFB (SCREEN+(2*2048)+(1*256)+(4*32))&255,(SCREEN+(2*2048)+(3*256)+(4*32))&255,(SCREEN+(2*2048)+(5*256)+(4*32))&255,(SCREEN+(2*2048)+(7*256)+(4*32))&255
 DEFB (SCREEN+(2*2048)+(1*256)+(5*32))&255,(SCREEN+(2*2048)+(3*256)+(5*32))&255,(SCREEN+(2*2048)+(5*256)+(5*32))&255,(SCREEN+(2*2048)+(7*256)+(5*32))&255
 DEFB (SCREEN+(2*2048)+(1*256)+(6*32))&255,(SCREEN+(2*2048)+(3*256)+(6*32))&255,(SCREEN+(2*2048)+(5*256)+(6*32))&255,(SCREEN+(2*2048)+(7*256)+(6*32))&255
 DEFB (SCREEN+(2*2048)+(1*256)+(7*32))&255,(SCREEN+(2*2048)+(3*256)+(7*32))&255,(SCREEN+(2*2048)+(5*256)+(7*32))&255,(SCREEN+(2*2048)+(7*256)+(7*32))&255

ALIGN $100
ScrBufH
 DB (SCREEN+(0*2048)+(0*256)+(0*32))/256,(SCREEN+(0*2048)+(1*256)+(0*32))/256,(SCREEN+(0*2048)+(2*256)+(0*32))/256,(SCREEN+(0*2048)+(3*256)+(0*32))/256,(SCREEN+(0*2048)+(4*256)+(0*32))/256,(SCREEN+(0*2048)+(5*256)+(0*32))/256,(SCREEN+(0*2048)+(6*256)+(0*32))/256,(SCREEN+(0*2048)+(7*256)+(0*32))/256
 DB (SCREEN+(0*2048)+(0*256)+(1*32))/256,(SCREEN+(0*2048)+(1*256)+(1*32))/256,(SCREEN+(0*2048)+(2*256)+(1*32))/256,(SCREEN+(0*2048)+(3*256)+(1*32))/256,(SCREEN+(0*2048)+(4*256)+(1*32))/256,(SCREEN+(0*2048)+(5*256)+(1*32))/256,(SCREEN+(0*2048)+(6*256)+(1*32))/256,(SCREEN+(0*2048)+(7*256)+(1*32))/256
 DB (SCREEN+(0*2048)+(0*256)+(2*32))/256,(SCREEN+(0*2048)+(1*256)+(2*32))/256,(SCREEN+(0*2048)+(2*256)+(2*32))/256,(SCREEN+(0*2048)+(3*256)+(2*32))/256,(SCREEN+(0*2048)+(4*256)+(2*32))/256,(SCREEN+(0*2048)+(5*256)+(2*32))/256,(SCREEN+(0*2048)+(6*256)+(2*32))/256,(SCREEN+(0*2048)+(7*256)+(2*32))/256
 DB (SCREEN+(0*2048)+(0*256)+(3*32))/256,(SCREEN+(0*2048)+(1*256)+(3*32))/256,(SCREEN+(0*2048)+(2*256)+(3*32))/256,(SCREEN+(0*2048)+(3*256)+(3*32))/256,(SCREEN+(0*2048)+(4*256)+(3*32))/256,(SCREEN+(0*2048)+(5*256)+(3*32))/256,(SCREEN+(0*2048)+(6*256)+(3*32))/256,(SCREEN+(0*2048)+(7*256)+(3*32))/256
 DB (SCREEN+(0*2048)+(0*256)+(4*32))/256,(SCREEN+(0*2048)+(1*256)+(4*32))/256,(SCREEN+(0*2048)+(2*256)+(4*32))/256,(SCREEN+(0*2048)+(3*256)+(4*32))/256,(SCREEN+(0*2048)+(4*256)+(4*32))/256,(SCREEN+(0*2048)+(5*256)+(4*32))/256,(SCREEN+(0*2048)+(6*256)+(4*32))/256,(SCREEN+(0*2048)+(7*256)+(4*32))/256
 DB (SCREEN+(0*2048)+(0*256)+(5*32))/256,(SCREEN+(0*2048)+(1*256)+(5*32))/256,(SCREEN+(0*2048)+(2*256)+(5*32))/256,(SCREEN+(0*2048)+(3*256)+(5*32))/256,(SCREEN+(0*2048)+(4*256)+(5*32))/256,(SCREEN+(0*2048)+(5*256)+(5*32))/256,(SCREEN+(0*2048)+(6*256)+(5*32))/256,(SCREEN+(0*2048)+(7*256)+(5*32))/256
 DB (SCREEN+(0*2048)+(0*256)+(6*32))/256,(SCREEN+(0*2048)+(1*256)+(6*32))/256,(SCREEN+(0*2048)+(2*256)+(6*32))/256,(SCREEN+(0*2048)+(3*256)+(6*32))/256,(SCREEN+(0*2048)+(4*256)+(6*32))/256,(SCREEN+(0*2048)+(5*256)+(6*32))/256,(SCREEN+(0*2048)+(6*256)+(6*32))/256,(SCREEN+(0*2048)+(7*256)+(6*32))/256
 DB (SCREEN+(0*2048)+(0*256)+(7*32))/256,(SCREEN+(0*2048)+(1*256)+(7*32))/256,(SCREEN+(0*2048)+(2*256)+(7*32))/256,(SCREEN+(0*2048)+(3*256)+(7*32))/256,(SCREEN+(0*2048)+(4*256)+(7*32))/256,(SCREEN+(0*2048)+(5*256)+(7*32))/256,(SCREEN+(0*2048)+(6*256)+(7*32))/256,(SCREEN+(0*2048)+(7*256)+(7*32))/256
 DB (SCREEN+(1*2048)+(0*256)+(0*32))/256,(SCREEN+(1*2048)+(1*256)+(0*32))/256,(SCREEN+(1*2048)+(2*256)+(0*32))/256,(SCREEN+(1*2048)+(3*256)+(0*32))/256,(SCREEN+(1*2048)+(4*256)+(0*32))/256,(SCREEN+(1*2048)+(5*256)+(0*32))/256,(SCREEN+(1*2048)+(6*256)+(0*32))/256,(SCREEN+(1*2048)+(7*256)+(0*32))/256
 DB (SCREEN+(1*2048)+(0*256)+(1*32))/256,(SCREEN+(1*2048)+(1*256)+(1*32))/256,(SCREEN+(1*2048)+(2*256)+(1*32))/256,(SCREEN+(1*2048)+(3*256)+(1*32))/256,(SCREEN+(1*2048)+(4*256)+(1*32))/256,(SCREEN+(1*2048)+(5*256)+(1*32))/256,(SCREEN+(1*2048)+(6*256)+(1*32))/256,(SCREEN+(1*2048)+(7*256)+(1*32))/256
 DB (SCREEN+(1*2048)+(0*256)+(2*32))/256,(SCREEN+(1*2048)+(1*256)+(2*32))/256,(SCREEN+(1*2048)+(2*256)+(2*32))/256,(SCREEN+(1*2048)+(3*256)+(2*32))/256,(SCREEN+(1*2048)+(4*256)+(2*32))/256,(SCREEN+(1*2048)+(5*256)+(2*32))/256,(SCREEN+(1*2048)+(6*256)+(2*32))/256,(SCREEN+(1*2048)+(7*256)+(2*32))/256
 DB (SCREEN+(1*2048)+(0*256)+(3*32))/256,(SCREEN+(1*2048)+(1*256)+(3*32))/256,(SCREEN+(1*2048)+(2*256)+(3*32))/256,(SCREEN+(1*2048)+(3*256)+(3*32))/256,(SCREEN+(1*2048)+(4*256)+(3*32))/256,(SCREEN+(1*2048)+(5*256)+(3*32))/256,(SCREEN+(1*2048)+(6*256)+(3*32))/256,(SCREEN+(1*2048)+(7*256)+(3*32))/256
 DB (SCREEN+(1*2048)+(0*256)+(4*32))/256,(SCREEN+(1*2048)+(1*256)+(4*32))/256,(SCREEN+(1*2048)+(2*256)+(4*32))/256,(SCREEN+(1*2048)+(3*256)+(4*32))/256,(SCREEN+(1*2048)+(4*256)+(4*32))/256,(SCREEN+(1*2048)+(5*256)+(4*32))/256,(SCREEN+(1*2048)+(6*256)+(4*32))/256,(SCREEN+(1*2048)+(7*256)+(4*32))/256
 DB (SCREEN+(1*2048)+(0*256)+(5*32))/256,(SCREEN+(1*2048)+(1*256)+(5*32))/256,(SCREEN+(1*2048)+(2*256)+(5*32))/256,(SCREEN+(1*2048)+(3*256)+(5*32))/256,(SCREEN+(1*2048)+(4*256)+(5*32))/256,(SCREEN+(1*2048)+(5*256)+(5*32))/256,(SCREEN+(1*2048)+(6*256)+(5*32))/256,(SCREEN+(1*2048)+(7*256)+(5*32))/256
 DB (SCREEN+(1*2048)+(0*256)+(6*32))/256,(SCREEN+(1*2048)+(1*256)+(6*32))/256,(SCREEN+(1*2048)+(2*256)+(6*32))/256,(SCREEN+(1*2048)+(3*256)+(6*32))/256,(SCREEN+(1*2048)+(4*256)+(6*32))/256,(SCREEN+(1*2048)+(5*256)+(6*32))/256,(SCREEN+(1*2048)+(6*256)+(6*32))/256,(SCREEN+(1*2048)+(7*256)+(6*32))/256
 DB (SCREEN+(1*2048)+(0*256)+(7*32))/256,(SCREEN+(1*2048)+(1*256)+(7*32))/256,(SCREEN+(1*2048)+(2*256)+(7*32))/256,(SCREEN+(1*2048)+(3*256)+(7*32))/256,(SCREEN+(1*2048)+(4*256)+(7*32))/256,(SCREEN+(1*2048)+(5*256)+(7*32))/256,(SCREEN+(1*2048)+(6*256)+(7*32))/256,(SCREEN+(1*2048)+(7*256)+(7*32))/256
 DB (SCREEN+(2*2048)+(0*256)+(0*32))/256,(SCREEN+(2*2048)+(1*256)+(0*32))/256,(SCREEN+(2*2048)+(2*256)+(0*32))/256,(SCREEN+(2*2048)+(3*256)+(0*32))/256,(SCREEN+(2*2048)+(4*256)+(0*32))/256,(SCREEN+(2*2048)+(5*256)+(0*32))/256,(SCREEN+(2*2048)+(6*256)+(0*32))/256,(SCREEN+(2*2048)+(7*256)+(0*32))/256
 DB (SCREEN+(2*2048)+(0*256)+(1*32))/256,(SCREEN+(2*2048)+(1*256)+(1*32))/256,(SCREEN+(2*2048)+(2*256)+(1*32))/256,(SCREEN+(2*2048)+(3*256)+(1*32))/256,(SCREEN+(2*2048)+(4*256)+(1*32))/256,(SCREEN+(2*2048)+(5*256)+(1*32))/256,(SCREEN+(2*2048)+(6*256)+(1*32))/256,(SCREEN+(2*2048)+(7*256)+(1*32))/256
 DB (SCREEN+(2*2048)+(0*256)+(2*32))/256,(SCREEN+(2*2048)+(1*256)+(2*32))/256,(SCREEN+(2*2048)+(2*256)+(2*32))/256,(SCREEN+(2*2048)+(3*256)+(2*32))/256,(SCREEN+(2*2048)+(4*256)+(2*32))/256,(SCREEN+(2*2048)+(5*256)+(2*32))/256,(SCREEN+(2*2048)+(6*256)+(2*32))/256,(SCREEN+(2*2048)+(7*256)+(2*32))/256
 DB (SCREEN+(2*2048)+(0*256)+(3*32))/256,(SCREEN+(2*2048)+(1*256)+(3*32))/256,(SCREEN+(2*2048)+(2*256)+(3*32))/256,(SCREEN+(2*2048)+(3*256)+(3*32))/256,(SCREEN+(2*2048)+(4*256)+(3*32))/256,(SCREEN+(2*2048)+(5*256)+(3*32))/256,(SCREEN+(2*2048)+(6*256)+(3*32))/256,(SCREEN+(2*2048)+(7*256)+(3*32))/256
 DB (SCREEN+(2*2048)+(0*256)+(4*32))/256,(SCREEN+(2*2048)+(1*256)+(4*32))/256,(SCREEN+(2*2048)+(2*256)+(4*32))/256,(SCREEN+(2*2048)+(3*256)+(4*32))/256,(SCREEN+(2*2048)+(4*256)+(4*32))/256,(SCREEN+(2*2048)+(5*256)+(4*32))/256,(SCREEN+(2*2048)+(6*256)+(4*32))/256,(SCREEN+(2*2048)+(7*256)+(4*32))/256
 DB (SCREEN+(2*2048)+(0*256)+(5*32))/256,(SCREEN+(2*2048)+(1*256)+(5*32))/256,(SCREEN+(2*2048)+(2*256)+(5*32))/256,(SCREEN+(2*2048)+(3*256)+(5*32))/256,(SCREEN+(2*2048)+(4*256)+(5*32))/256,(SCREEN+(2*2048)+(5*256)+(5*32))/256,(SCREEN+(2*2048)+(6*256)+(5*32))/256,(SCREEN+(2*2048)+(7*256)+(5*32))/256
 DB (SCREEN+(2*2048)+(0*256)+(6*32))/256,(SCREEN+(2*2048)+(1*256)+(6*32))/256,(SCREEN+(2*2048)+(2*256)+(6*32))/256,(SCREEN+(2*2048)+(3*256)+(6*32))/256,(SCREEN+(2*2048)+(4*256)+(6*32))/256,(SCREEN+(2*2048)+(5*256)+(6*32))/256,(SCREEN+(2*2048)+(6*256)+(6*32))/256,(SCREEN+(2*2048)+(7*256)+(6*32))/256
 DB (SCREEN+(2*2048)+(0*256)+(7*32))/256,(SCREEN+(2*2048)+(1*256)+(7*32))/256,(SCREEN+(2*2048)+(2*256)+(7*32))/256,(SCREEN+(2*2048)+(3*256)+(7*32))/256,(SCREEN+(2*2048)+(4*256)+(7*32))/256,(SCREEN+(2*2048)+(5*256)+(7*32))/256,(SCREEN+(2*2048)+(6*256)+(7*32))/256,(SCREEN+(2*2048)+(7*256)+(7*32))/256

ALIGN $100
ScrBufL
 DB (SCREEN+(0*2048)+(0*256)+(0*32))&255,(SCREEN+(0*2048)+(1*256)+(0*32))&255,(SCREEN+(0*2048)+(2*256)+(0*32))&255,(SCREEN+(0*2048)+(3*256)+(0*32))&255,(SCREEN+(0*2048)+(4*256)+(0*32))&255,(SCREEN+(0*2048)+(5*256)+(0*32))&255,(SCREEN+(0*2048)+(6*256)+(0*32))&255,(SCREEN+(0*2048)+(7*256)+(0*32))&255
 DB (SCREEN+(0*2048)+(0*256)+(1*32))&255,(SCREEN+(0*2048)+(1*256)+(1*32))&255,(SCREEN+(0*2048)+(2*256)+(1*32))&255,(SCREEN+(0*2048)+(3*256)+(1*32))&255,(SCREEN+(0*2048)+(4*256)+(1*32))&255,(SCREEN+(0*2048)+(5*256)+(1*32))&255,(SCREEN+(0*2048)+(6*256)+(1*32))&255,(SCREEN+(0*2048)+(7*256)+(1*32))&255
 DB (SCREEN+(0*2048)+(0*256)+(2*32))&255,(SCREEN+(0*2048)+(1*256)+(2*32))&255,(SCREEN+(0*2048)+(2*256)+(2*32))&255,(SCREEN+(0*2048)+(3*256)+(2*32))&255,(SCREEN+(0*2048)+(4*256)+(2*32))&255,(SCREEN+(0*2048)+(5*256)+(2*32))&255,(SCREEN+(0*2048)+(6*256)+(2*32))&255,(SCREEN+(0*2048)+(7*256)+(2*32))&255
 DB (SCREEN+(0*2048)+(0*256)+(3*32))&255,(SCREEN+(0*2048)+(1*256)+(3*32))&255,(SCREEN+(0*2048)+(2*256)+(3*32))&255,(SCREEN+(0*2048)+(3*256)+(3*32))&255,(SCREEN+(0*2048)+(4*256)+(3*32))&255,(SCREEN+(0*2048)+(5*256)+(3*32))&255,(SCREEN+(0*2048)+(6*256)+(3*32))&255,(SCREEN+(0*2048)+(7*256)+(3*32))&255
 DB (SCREEN+(0*2048)+(0*256)+(4*32))&255,(SCREEN+(0*2048)+(1*256)+(4*32))&255,(SCREEN+(0*2048)+(2*256)+(4*32))&255,(SCREEN+(0*2048)+(3*256)+(4*32))&255,(SCREEN+(0*2048)+(4*256)+(4*32))&255,(SCREEN+(0*2048)+(5*256)+(4*32))&255,(SCREEN+(0*2048)+(6*256)+(4*32))&255,(SCREEN+(0*2048)+(7*256)+(4*32))&255
 DB (SCREEN+(0*2048)+(0*256)+(5*32))&255,(SCREEN+(0*2048)+(1*256)+(5*32))&255,(SCREEN+(0*2048)+(2*256)+(5*32))&255,(SCREEN+(0*2048)+(3*256)+(5*32))&255,(SCREEN+(0*2048)+(4*256)+(5*32))&255,(SCREEN+(0*2048)+(5*256)+(5*32))&255,(SCREEN+(0*2048)+(6*256)+(5*32))&255,(SCREEN+(0*2048)+(7*256)+(5*32))&255
 DB (SCREEN+(0*2048)+(0*256)+(6*32))&255,(SCREEN+(0*2048)+(1*256)+(6*32))&255,(SCREEN+(0*2048)+(2*256)+(6*32))&255,(SCREEN+(0*2048)+(3*256)+(6*32))&255,(SCREEN+(0*2048)+(4*256)+(6*32))&255,(SCREEN+(0*2048)+(5*256)+(6*32))&255,(SCREEN+(0*2048)+(6*256)+(6*32))&255,(SCREEN+(0*2048)+(7*256)+(6*32))&255
 DB (SCREEN+(0*2048)+(0*256)+(7*32))&255,(SCREEN+(0*2048)+(1*256)+(7*32))&255,(SCREEN+(0*2048)+(2*256)+(7*32))&255,(SCREEN+(0*2048)+(3*256)+(7*32))&255,(SCREEN+(0*2048)+(4*256)+(7*32))&255,(SCREEN+(0*2048)+(5*256)+(7*32))&255,(SCREEN+(0*2048)+(6*256)+(7*32))&255,(SCREEN+(0*2048)+(7*256)+(7*32))&255
 DB (SCREEN+(1*2048)+(0*256)+(0*32))&255,(SCREEN+(1*2048)+(1*256)+(0*32))&255,(SCREEN+(1*2048)+(2*256)+(0*32))&255,(SCREEN+(1*2048)+(3*256)+(0*32))&255,(SCREEN+(1*2048)+(4*256)+(0*32))&255,(SCREEN+(1*2048)+(5*256)+(0*32))&255,(SCREEN+(1*2048)+(6*256)+(0*32))&255,(SCREEN+(1*2048)+(7*256)+(0*32))&255
 DB (SCREEN+(1*2048)+(0*256)+(1*32))&255,(SCREEN+(1*2048)+(1*256)+(1*32))&255,(SCREEN+(1*2048)+(2*256)+(1*32))&255,(SCREEN+(1*2048)+(3*256)+(1*32))&255,(SCREEN+(1*2048)+(4*256)+(1*32))&255,(SCREEN+(1*2048)+(5*256)+(1*32))&255,(SCREEN+(1*2048)+(6*256)+(1*32))&255,(SCREEN+(1*2048)+(7*256)+(1*32))&255
 DB (SCREEN+(1*2048)+(0*256)+(2*32))&255,(SCREEN+(1*2048)+(1*256)+(2*32))&255,(SCREEN+(1*2048)+(2*256)+(2*32))&255,(SCREEN+(1*2048)+(3*256)+(2*32))&255,(SCREEN+(1*2048)+(4*256)+(2*32))&255,(SCREEN+(1*2048)+(5*256)+(2*32))&255,(SCREEN+(1*2048)+(6*256)+(2*32))&255,(SCREEN+(1*2048)+(7*256)+(2*32))&255
 DB (SCREEN+(1*2048)+(0*256)+(3*32))&255,(SCREEN+(1*2048)+(1*256)+(3*32))&255,(SCREEN+(1*2048)+(2*256)+(3*32))&255,(SCREEN+(1*2048)+(3*256)+(3*32))&255,(SCREEN+(1*2048)+(4*256)+(3*32))&255,(SCREEN+(1*2048)+(5*256)+(3*32))&255,(SCREEN+(1*2048)+(6*256)+(3*32))&255,(SCREEN+(1*2048)+(7*256)+(3*32))&255
 DB (SCREEN+(1*2048)+(0*256)+(4*32))&255,(SCREEN+(1*2048)+(1*256)+(4*32))&255,(SCREEN+(1*2048)+(2*256)+(4*32))&255,(SCREEN+(1*2048)+(3*256)+(4*32))&255,(SCREEN+(1*2048)+(4*256)+(4*32))&255,(SCREEN+(1*2048)+(5*256)+(4*32))&255,(SCREEN+(1*2048)+(6*256)+(4*32))&255,(SCREEN+(1*2048)+(7*256)+(4*32))&255
 DB (SCREEN+(1*2048)+(0*256)+(5*32))&255,(SCREEN+(1*2048)+(1*256)+(5*32))&255,(SCREEN+(1*2048)+(2*256)+(5*32))&255,(SCREEN+(1*2048)+(3*256)+(5*32))&255,(SCREEN+(1*2048)+(4*256)+(5*32))&255,(SCREEN+(1*2048)+(5*256)+(5*32))&255,(SCREEN+(1*2048)+(6*256)+(5*32))&255,(SCREEN+(1*2048)+(7*256)+(5*32))&255
 DB (SCREEN+(1*2048)+(0*256)+(6*32))&255,(SCREEN+(1*2048)+(1*256)+(6*32))&255,(SCREEN+(1*2048)+(2*256)+(6*32))&255,(SCREEN+(1*2048)+(3*256)+(6*32))&255,(SCREEN+(1*2048)+(4*256)+(6*32))&255,(SCREEN+(1*2048)+(5*256)+(6*32))&255,(SCREEN+(1*2048)+(6*256)+(6*32))&255,(SCREEN+(1*2048)+(7*256)+(6*32))&255
 DB (SCREEN+(1*2048)+(0*256)+(7*32))&255,(SCREEN+(1*2048)+(1*256)+(7*32))&255,(SCREEN+(1*2048)+(2*256)+(7*32))&255,(SCREEN+(1*2048)+(3*256)+(7*32))&255,(SCREEN+(1*2048)+(4*256)+(7*32))&255,(SCREEN+(1*2048)+(5*256)+(7*32))&255,(SCREEN+(1*2048)+(6*256)+(7*32))&255,(SCREEN+(1*2048)+(7*256)+(7*32))&255
 DB (SCREEN+(2*2048)+(0*256)+(0*32))&255,(SCREEN+(2*2048)+(1*256)+(0*32))&255,(SCREEN+(2*2048)+(2*256)+(0*32))&255,(SCREEN+(2*2048)+(3*256)+(0*32))&255,(SCREEN+(2*2048)+(4*256)+(0*32))&255,(SCREEN+(2*2048)+(5*256)+(0*32))&255,(SCREEN+(2*2048)+(6*256)+(0*32))&255,(SCREEN+(2*2048)+(7*256)+(0*32))&255
 DB (SCREEN+(2*2048)+(0*256)+(1*32))&255,(SCREEN+(2*2048)+(1*256)+(1*32))&255,(SCREEN+(2*2048)+(2*256)+(1*32))&255,(SCREEN+(2*2048)+(3*256)+(1*32))&255,(SCREEN+(2*2048)+(4*256)+(1*32))&255,(SCREEN+(2*2048)+(5*256)+(1*32))&255,(SCREEN+(2*2048)+(6*256)+(1*32))&255,(SCREEN+(2*2048)+(7*256)+(1*32))&255
 DB (SCREEN+(2*2048)+(0*256)+(2*32))&255,(SCREEN+(2*2048)+(1*256)+(2*32))&255,(SCREEN+(2*2048)+(2*256)+(2*32))&255,(SCREEN+(2*2048)+(3*256)+(2*32))&255,(SCREEN+(2*2048)+(4*256)+(2*32))&255,(SCREEN+(2*2048)+(5*256)+(2*32))&255,(SCREEN+(2*2048)+(6*256)+(2*32))&255,(SCREEN+(2*2048)+(7*256)+(2*32))&255
 DB (SCREEN+(2*2048)+(0*256)+(3*32))&255,(SCREEN+(2*2048)+(1*256)+(3*32))&255,(SCREEN+(2*2048)+(2*256)+(3*32))&255,(SCREEN+(2*2048)+(3*256)+(3*32))&255,(SCREEN+(2*2048)+(4*256)+(3*32))&255,(SCREEN+(2*2048)+(5*256)+(3*32))&255,(SCREEN+(2*2048)+(6*256)+(3*32))&255,(SCREEN+(2*2048)+(7*256)+(3*32))&255
 DB (SCREEN+(2*2048)+(0*256)+(4*32))&255,(SCREEN+(2*2048)+(1*256)+(4*32))&255,(SCREEN+(2*2048)+(2*256)+(4*32))&255,(SCREEN+(2*2048)+(3*256)+(4*32))&255,(SCREEN+(2*2048)+(4*256)+(4*32))&255,(SCREEN+(2*2048)+(5*256)+(4*32))&255,(SCREEN+(2*2048)+(6*256)+(4*32))&255,(SCREEN+(2*2048)+(7*256)+(4*32))&255
 DB (SCREEN+(2*2048)+(0*256)+(5*32))&255,(SCREEN+(2*2048)+(1*256)+(5*32))&255,(SCREEN+(2*2048)+(2*256)+(5*32))&255,(SCREEN+(2*2048)+(3*256)+(5*32))&255,(SCREEN+(2*2048)+(4*256)+(5*32))&255,(SCREEN+(2*2048)+(5*256)+(5*32))&255,(SCREEN+(2*2048)+(6*256)+(5*32))&255,(SCREEN+(2*2048)+(7*256)+(5*32))&255
 DB (SCREEN+(2*2048)+(0*256)+(6*32))&255,(SCREEN+(2*2048)+(1*256)+(6*32))&255,(SCREEN+(2*2048)+(2*256)+(6*32))&255,(SCREEN+(2*2048)+(3*256)+(6*32))&255,(SCREEN+(2*2048)+(4*256)+(6*32))&255,(SCREEN+(2*2048)+(5*256)+(6*32))&255,(SCREEN+(2*2048)+(6*256)+(6*32))&255,(SCREEN+(2*2048)+(7*256)+(6*32))&255
 DB (SCREEN+(2*2048)+(0*256)+(7*32))&255,(SCREEN+(2*2048)+(1*256)+(7*32))&255,(SCREEN+(2*2048)+(2*256)+(7*32))&255,(SCREEN+(2*2048)+(3*256)+(7*32))&255,(SCREEN+(2*2048)+(4*256)+(7*32))&255,(SCREEN+(2*2048)+(5*256)+(7*32))&255,(SCREEN+(2*2048)+(6*256)+(7*32))&255,(SCREEN+(2*2048)+(7*256)+(7*32))&255

ALIGN $100
ScrBufY
 DEFS 8,0
 DEFS 8,1
 DEFS 8,2
 DEFS 8,3
 DEFS 8,4
 DEFS 8,5
 DEFS 8,6
 DEFS 8,7
 DEFS 8,8
 DEFS 8,9
 DEFS 8,10
 DEFS 8,11
 DEFS 8,12
 DEFS 8,13
 DEFS 8,14
 DEFS 8,15
 DEFS 8,16
 DEFS 8,17
 DEFS 8,18
 DEFS 8,19
 DEFS 8,20
 DEFS 8,21
 DEFS 8,22
 DEFS 8,23
 DEFS 8,24
 DEFS 8,25
 DEFS 8,26
 DEFS 8,27
 DEFS 8,28
 DEFS 8,29
 DEFS 8,30
 DEFS 8,31

ALIGN $100

ScrBufSprY
 DEFB 0,2,4,6,8,10,12,14
 DEFB 0,2,4,6,8,10,12,14
 DEFB 0,2,4,6,8,10,12,14
 DEFB 0,2,4,6,8,10,12,14
 DEFB 0,2,4,6,8,10,12,14
 DEFB 0,2,4,6,8,10,12,14
 DEFB 0,2,4,6,8,10,12,14
 DEFB 0,2,4,6,8,10,12,14
 DEFB 0,2,4,6,8,10,12,14
 DEFB 0,2,4,6,8,10,12,14
 DEFB 0,2,4,6,8,10,12,14
 DEFB 0,2,4,6,8,10,12,14
 DEFB 0,2,4,6,8,10,12,14
 DEFB 0,2,4,6,8,10,12,14
 DEFB 0,2,4,6,8,10,12,14
 DEFB 0,2,4,6,8,10,12,14
 DEFB 0,2,4,6,8,10,12,14
 DEFB 0,2,4,6,8,10,12,14
 DEFB 0,2,4,6,8,10,12,14
 DEFB 0,2,4,6,8,10,12,14
 DEFB 0,2,4,6,8,10,12,14
 DEFB 0,2,4,6,8,10,12,14
 DEFB 0,2,4,6,8,10,12,14
 DEFB 0,2,4,6,8,10,12,14
 DEFB 0,2,4,6,8,10,12,14
 DEFB 0,2,4,6,8,10,12,14
 DEFB 0,2,4,6,8,10,12,14
 DEFB 0,2,4,6,8,10,12,14
 DEFB 0,2,4,6,8,10,12,14

 DEFB 0,2,4,6,8,10,12,14
 DEFB 0,2,4,6,8,10,12,14
 DEFB 0,2,4,6,8,10,12,14

ALIGN $100
SPR_LINE_JMP_TAB_LO
 db EVEN_LINE_0 &255, ODD_LINE_1 &255, EVEN_LINE_2 &255, ODD_LINE_3 &255, EVEN_LINE_4 &255, ODD_LINE_5 &255, EVEN_LINE_6 &255, ODD_LINE_7 &255
 db EVEN_LINE_0 &255, ODD_LINE_1 &255, EVEN_LINE_2 &255, ODD_LINE_3 &255, EVEN_LINE_4 &255, ODD_LINE_5 &255, EVEN_LINE_6 &255, ODD_LINE_7 &255
 db EVEN_LINE_0 &255, ODD_LINE_1 &255, EVEN_LINE_2 &255, ODD_LINE_3 &255, EVEN_LINE_4 &255, ODD_LINE_5 &255, EVEN_LINE_6 &255, ODD_LINE_7 &255
 db EVEN_LINE_0 &255, ODD_LINE_1 &255, EVEN_LINE_2 &255, ODD_LINE_3 &255, EVEN_LINE_4 &255, ODD_LINE_5 &255, EVEN_LINE_6 &255, ODD_LINE_7 &255
 db EVEN_LINE_0 &255, ODD_LINE_1 &255, EVEN_LINE_2 &255, ODD_LINE_3 &255, EVEN_LINE_4 &255, ODD_LINE_5 &255, EVEN_LINE_6 &255, ODD_LINE_7 &255
 db EVEN_LINE_0 &255, ODD_LINE_1 &255, EVEN_LINE_2 &255, ODD_LINE_3 &255, EVEN_LINE_4 &255, ODD_LINE_5 &255, EVEN_LINE_6 &255, ODD_LINE_7 &255
 db EVEN_LINE_0 &255, ODD_LINE_1 &255, EVEN_LINE_2 &255, ODD_LINE_3 &255, EVEN_LINE_4 &255, ODD_LINE_5 &255, EVEN_LINE_6 &255, ODD_LINE_7 &255
 db EVEN_LINE_0 &255, ODD_LINE_1 &255, EVEN_LINE_2 &255, ODD_LINE_3 &255, EVEN_LINE_4 &255, ODD_LINE_5 &255, EVEN_LINE_6 &255, ODD_LINE_7 &255
 db EVEN_LINE_0 &255, ODD_LINE_1 &255, EVEN_LINE_2 &255, ODD_LINE_3 &255, EVEN_LINE_4 &255, ODD_LINE_5 &255, EVEN_LINE_6 &255, ODD_LINE_7 &255
 db EVEN_LINE_0 &255, ODD_LINE_1 &255, EVEN_LINE_2 &255, ODD_LINE_3 &255, EVEN_LINE_4 &255, ODD_LINE_5 &255, EVEN_LINE_6 &255, ODD_LINE_7 &255
 db EVEN_LINE_0 &255, ODD_LINE_1 &255, EVEN_LINE_2 &255, ODD_LINE_3 &255, EVEN_LINE_4 &255, ODD_LINE_5 &255, EVEN_LINE_6 &255, ODD_LINE_7 &255
 db EVEN_LINE_0 &255, ODD_LINE_1 &255, EVEN_LINE_2 &255, ODD_LINE_3 &255, EVEN_LINE_4 &255, ODD_LINE_5 &255, EVEN_LINE_6 &255, ODD_LINE_7 &255
 db EVEN_LINE_0 &255, ODD_LINE_1 &255, EVEN_LINE_2 &255, ODD_LINE_3 &255, EVEN_LINE_4 &255, ODD_LINE_5 &255, EVEN_LINE_6 &255, ODD_LINE_7 &255
 db EVEN_LINE_0 &255, ODD_LINE_1 &255, EVEN_LINE_2 &255, ODD_LINE_3 &255, EVEN_LINE_4 &255, ODD_LINE_5 &255, EVEN_LINE_6 &255, ODD_LINE_7 &255
 db EVEN_LINE_0 &255, ODD_LINE_1 &255, EVEN_LINE_2 &255, ODD_LINE_3 &255, EVEN_LINE_4 &255, ODD_LINE_5 &255, EVEN_LINE_6 &255, ODD_LINE_7 &255
 db EVEN_LINE_0 &255, ODD_LINE_1 &255, EVEN_LINE_2 &255, ODD_LINE_3 &255, EVEN_LINE_4 &255, ODD_LINE_5 &255, EVEN_LINE_6 &255, ODD_LINE_7 &255
 db EVEN_LINE_0 &255, ODD_LINE_1 &255, EVEN_LINE_2 &255, ODD_LINE_3 &255, EVEN_LINE_4 &255, ODD_LINE_5 &255, EVEN_LINE_6 &255, ODD_LINE_7 &255
 db EVEN_LINE_0 &255, ODD_LINE_1 &255, EVEN_LINE_2 &255, ODD_LINE_3 &255, EVEN_LINE_4 &255, ODD_LINE_5 &255, EVEN_LINE_6 &255, ODD_LINE_7 &255
 db EVEN_LINE_0 &255, ODD_LINE_1 &255, EVEN_LINE_2 &255, ODD_LINE_3 &255, EVEN_LINE_4 &255, ODD_LINE_5 &255, EVEN_LINE_6 &255, ODD_LINE_7 &255
 db EVEN_LINE_0 &255, ODD_LINE_1 &255, EVEN_LINE_2 &255, ODD_LINE_3 &255, EVEN_LINE_4 &255, ODD_LINE_5 &255, EVEN_LINE_6 &255, ODD_LINE_7 &255
 db EVEN_LINE_0 &255, ODD_LINE_1 &255, EVEN_LINE_2 &255, ODD_LINE_3 &255, EVEN_LINE_4 &255, ODD_LINE_5 &255, EVEN_LINE_6 &255, ODD_LINE_7 &255
 db EVEN_LINE_0 &255, ODD_LINE_1 &255, EVEN_LINE_2 &255, ODD_LINE_3 &255, EVEN_LINE_4 &255, ODD_LINE_5 &255, EVEN_LINE_6 &255, ODD_LINE_7 &255
 db EVEN_LINE_0 &255, ODD_LINE_1 &255, EVEN_LINE_2 &255, ODD_LINE_3 &255, EVEN_LINE_4 &255, ODD_LINE_5 &255, EVEN_LINE_6 &255, ODD_LINE_7 &255
 db EVEN_LINE_0 &255, ODD_LINE_1 &255, EVEN_LINE_2 &255, ODD_LINE_3 &255, EVEN_LINE_4 &255, ODD_LINE_5 &255, EVEN_LINE_6 &255, ODD_LINE_7 &255
ALIGN $100
SPR_LINE_JMP_TAB_HI
 db EVEN_LINE_0 /256, ODD_LINE_1 /256, EVEN_LINE_2 /256, ODD_LINE_3 /256, EVEN_LINE_4 /256, ODD_LINE_5 /256, EVEN_LINE_6 /256, ODD_LINE_7 /256
 db EVEN_LINE_0 /256, ODD_LINE_1 /256, EVEN_LINE_2 /256, ODD_LINE_3 /256, EVEN_LINE_4 /256, ODD_LINE_5 /256, EVEN_LINE_6 /256, ODD_LINE_7 /256
 db EVEN_LINE_0 /256, ODD_LINE_1 /256, EVEN_LINE_2 /256, ODD_LINE_3 /256, EVEN_LINE_4 /256, ODD_LINE_5 /256, EVEN_LINE_6 /256, ODD_LINE_7 /256
 db EVEN_LINE_0 /256, ODD_LINE_1 /256, EVEN_LINE_2 /256, ODD_LINE_3 /256, EVEN_LINE_4 /256, ODD_LINE_5 /256, EVEN_LINE_6 /256, ODD_LINE_7 /256
 db EVEN_LINE_0 /256, ODD_LINE_1 /256, EVEN_LINE_2 /256, ODD_LINE_3 /256, EVEN_LINE_4 /256, ODD_LINE_5 /256, EVEN_LINE_6 /256, ODD_LINE_7 /256
 db EVEN_LINE_0 /256, ODD_LINE_1 /256, EVEN_LINE_2 /256, ODD_LINE_3 /256, EVEN_LINE_4 /256, ODD_LINE_5 /256, EVEN_LINE_6 /256, ODD_LINE_7 /256
 db EVEN_LINE_0 /256, ODD_LINE_1 /256, EVEN_LINE_2 /256, ODD_LINE_3 /256, EVEN_LINE_4 /256, ODD_LINE_5 /256, EVEN_LINE_6 /256, ODD_LINE_7 /256
 db EVEN_LINE_0 /256, ODD_LINE_1 /256, EVEN_LINE_2 /256, ODD_LINE_3 /256, EVEN_LINE_4 /256, ODD_LINE_5 /256, EVEN_LINE_6 /256, ODD_LINE_7 /256
 db EVEN_LINE_0 /256, ODD_LINE_1 /256, EVEN_LINE_2 /256, ODD_LINE_3 /256, EVEN_LINE_4 /256, ODD_LINE_5 /256, EVEN_LINE_6 /256, ODD_LINE_7 /256
 db EVEN_LINE_0 /256, ODD_LINE_1 /256, EVEN_LINE_2 /256, ODD_LINE_3 /256, EVEN_LINE_4 /256, ODD_LINE_5 /256, EVEN_LINE_6 /256, ODD_LINE_7 /256
 db EVEN_LINE_0 /256, ODD_LINE_1 /256, EVEN_LINE_2 /256, ODD_LINE_3 /256, EVEN_LINE_4 /256, ODD_LINE_5 /256, EVEN_LINE_6 /256, ODD_LINE_7 /256
 db EVEN_LINE_0 /256, ODD_LINE_1 /256, EVEN_LINE_2 /256, ODD_LINE_3 /256, EVEN_LINE_4 /256, ODD_LINE_5 /256, EVEN_LINE_6 /256, ODD_LINE_7 /256
 db EVEN_LINE_0 /256, ODD_LINE_1 /256, EVEN_LINE_2 /256, ODD_LINE_3 /256, EVEN_LINE_4 /256, ODD_LINE_5 /256, EVEN_LINE_6 /256, ODD_LINE_7 /256
 db EVEN_LINE_0 /256, ODD_LINE_1 /256, EVEN_LINE_2 /256, ODD_LINE_3 /256, EVEN_LINE_4 /256, ODD_LINE_5 /256, EVEN_LINE_6 /256, ODD_LINE_7 /256
 db EVEN_LINE_0 /256, ODD_LINE_1 /256, EVEN_LINE_2 /256, ODD_LINE_3 /256, EVEN_LINE_4 /256, ODD_LINE_5 /256, EVEN_LINE_6 /256, ODD_LINE_7 /256
 db EVEN_LINE_0 /256, ODD_LINE_1 /256, EVEN_LINE_2 /256, ODD_LINE_3 /256, EVEN_LINE_4 /256, ODD_LINE_5 /256, EVEN_LINE_6 /256, ODD_LINE_7 /256
 db EVEN_LINE_0 /256, ODD_LINE_1 /256, EVEN_LINE_2 /256, ODD_LINE_3 /256, EVEN_LINE_4 /256, ODD_LINE_5 /256, EVEN_LINE_6 /256, ODD_LINE_7 /256
 db EVEN_LINE_0 /256, ODD_LINE_1 /256, EVEN_LINE_2 /256, ODD_LINE_3 /256, EVEN_LINE_4 /256, ODD_LINE_5 /256, EVEN_LINE_6 /256, ODD_LINE_7 /256
 db EVEN_LINE_0 /256, ODD_LINE_1 /256, EVEN_LINE_2 /256, ODD_LINE_3 /256, EVEN_LINE_4 /256, ODD_LINE_5 /256, EVEN_LINE_6 /256, ODD_LINE_7 /256
 db EVEN_LINE_0 /256, ODD_LINE_1 /256, EVEN_LINE_2 /256, ODD_LINE_3 /256, EVEN_LINE_4 /256, ODD_LINE_5 /256, EVEN_LINE_6 /256, ODD_LINE_7 /256
 db EVEN_LINE_0 /256, ODD_LINE_1 /256, EVEN_LINE_2 /256, ODD_LINE_3 /256, EVEN_LINE_4 /256, ODD_LINE_5 /256, EVEN_LINE_6 /256, ODD_LINE_7 /256
 db EVEN_LINE_0 /256, ODD_LINE_1 /256, EVEN_LINE_2 /256, ODD_LINE_3 /256, EVEN_LINE_4 /256, ODD_LINE_5 /256, EVEN_LINE_6 /256, ODD_LINE_7 /256
 db EVEN_LINE_0 /256, ODD_LINE_1 /256, EVEN_LINE_2 /256, ODD_LINE_3 /256, EVEN_LINE_4 /256, ODD_LINE_5 /256, EVEN_LINE_6 /256, ODD_LINE_7 /256
 db EVEN_LINE_0 /256, ODD_LINE_1 /256, EVEN_LINE_2 /256, ODD_LINE_3 /256, EVEN_LINE_4 /256, ODD_LINE_5 /256, EVEN_LINE_6 /256, ODD_LINE_7 /256
 db EVEN_LINE_0 /256, ODD_LINE_1 /256, EVEN_LINE_2 /256, ODD_LINE_3 /256, EVEN_LINE_4 /256, ODD_LINE_5 /256, EVEN_LINE_6 /256, ODD_LINE_7 /256
 db EVEN_LINE_0 /256, ODD_LINE_1 /256, EVEN_LINE_2 /256, ODD_LINE_3 /256, EVEN_LINE_4 /256, ODD_LINE_5 /256, EVEN_LINE_6 /256, ODD_LINE_7 /256

;CLR_EVEN_LINE_2 = CLR_EVEN_LINE_0
;CLR_EVEN_LINE_4 = CLR_EVEN_LINE_0
;CLR_EVEN_LINE_6 = CLR_EVEN_LINE_0
;CLR_ODD_LINE_3 = CLR_ODD_LINE_1
;CLR_ODD_LINE_5 = CLR_ODD_LINE_1
;CLR_ODD_LINE_7 = CLR_ODD_LINE_1

ALIGN $100
CLR_LINE_JMP_TAB_LO
 db CLR_EVEN_LINE_0 &255, CLR_ODD_LINE_1 &255, CLR_EVEN_LINE_2 &255, CLR_ODD_LINE_3 &255, CLR_EVEN_LINE_4 &255, CLR_ODD_LINE_5 &255, CLR_EVEN_LINE_6 &255, CLR_ODD_LINE_7 &255
 db CLR_EVEN_LINE_0 &255, CLR_ODD_LINE_1 &255, CLR_EVEN_LINE_2 &255, CLR_ODD_LINE_3 &255, CLR_EVEN_LINE_4 &255, CLR_ODD_LINE_5 &255, CLR_EVEN_LINE_6 &255, CLR_ODD_LINE_7 &255
 db CLR_EVEN_LINE_0 &255, CLR_ODD_LINE_1 &255, CLR_EVEN_LINE_2 &255, CLR_ODD_LINE_3 &255, CLR_EVEN_LINE_4 &255, CLR_ODD_LINE_5 &255, CLR_EVEN_LINE_6 &255, CLR_ODD_LINE_7 &255
 db CLR_EVEN_LINE_0 &255, CLR_ODD_LINE_1 &255, CLR_EVEN_LINE_2 &255, CLR_ODD_LINE_3 &255, CLR_EVEN_LINE_4 &255, CLR_ODD_LINE_5 &255, CLR_EVEN_LINE_6 &255, CLR_ODD_LINE_7 &255
 db CLR_EVEN_LINE_0 &255, CLR_ODD_LINE_1 &255, CLR_EVEN_LINE_2 &255, CLR_ODD_LINE_3 &255, CLR_EVEN_LINE_4 &255, CLR_ODD_LINE_5 &255, CLR_EVEN_LINE_6 &255, CLR_ODD_LINE_7 &255
 db CLR_EVEN_LINE_0 &255, CLR_ODD_LINE_1 &255, CLR_EVEN_LINE_2 &255, CLR_ODD_LINE_3 &255, CLR_EVEN_LINE_4 &255, CLR_ODD_LINE_5 &255, CLR_EVEN_LINE_6 &255, CLR_ODD_LINE_7 &255
 db CLR_EVEN_LINE_0 &255, CLR_ODD_LINE_1 &255, CLR_EVEN_LINE_2 &255, CLR_ODD_LINE_3 &255, CLR_EVEN_LINE_4 &255, CLR_ODD_LINE_5 &255, CLR_EVEN_LINE_6 &255, CLR_ODD_LINE_7 &255
 db CLR_EVEN_LINE_0 &255, CLR_ODD_LINE_1 &255, CLR_EVEN_LINE_2 &255, CLR_ODD_LINE_3 &255, CLR_EVEN_LINE_4 &255, CLR_ODD_LINE_5 &255, CLR_EVEN_LINE_6 &255, CLR_ODD_LINE_7 &255
 db CLR_EVEN_LINE_0 &255, CLR_ODD_LINE_1 &255, CLR_EVEN_LINE_2 &255, CLR_ODD_LINE_3 &255, CLR_EVEN_LINE_4 &255, CLR_ODD_LINE_5 &255, CLR_EVEN_LINE_6 &255, CLR_ODD_LINE_7 &255
 db CLR_EVEN_LINE_0 &255, CLR_ODD_LINE_1 &255, CLR_EVEN_LINE_2 &255, CLR_ODD_LINE_3 &255, CLR_EVEN_LINE_4 &255, CLR_ODD_LINE_5 &255, CLR_EVEN_LINE_6 &255, CLR_ODD_LINE_7 &255
 db CLR_EVEN_LINE_0 &255, CLR_ODD_LINE_1 &255, CLR_EVEN_LINE_2 &255, CLR_ODD_LINE_3 &255, CLR_EVEN_LINE_4 &255, CLR_ODD_LINE_5 &255, CLR_EVEN_LINE_6 &255, CLR_ODD_LINE_7 &255
 db CLR_EVEN_LINE_0 &255, CLR_ODD_LINE_1 &255, CLR_EVEN_LINE_2 &255, CLR_ODD_LINE_3 &255, CLR_EVEN_LINE_4 &255, CLR_ODD_LINE_5 &255, CLR_EVEN_LINE_6 &255, CLR_ODD_LINE_7 &255
 db CLR_EVEN_LINE_0 &255, CLR_ODD_LINE_1 &255, CLR_EVEN_LINE_2 &255, CLR_ODD_LINE_3 &255, CLR_EVEN_LINE_4 &255, CLR_ODD_LINE_5 &255, CLR_EVEN_LINE_6 &255, CLR_ODD_LINE_7 &255
 db CLR_EVEN_LINE_0 &255, CLR_ODD_LINE_1 &255, CLR_EVEN_LINE_2 &255, CLR_ODD_LINE_3 &255, CLR_EVEN_LINE_4 &255, CLR_ODD_LINE_5 &255, CLR_EVEN_LINE_6 &255, CLR_ODD_LINE_7 &255
 db CLR_EVEN_LINE_0 &255, CLR_ODD_LINE_1 &255, CLR_EVEN_LINE_2 &255, CLR_ODD_LINE_3 &255, CLR_EVEN_LINE_4 &255, CLR_ODD_LINE_5 &255, CLR_EVEN_LINE_6 &255, CLR_ODD_LINE_7 &255
 db CLR_EVEN_LINE_0 &255, CLR_ODD_LINE_1 &255, CLR_EVEN_LINE_2 &255, CLR_ODD_LINE_3 &255, CLR_EVEN_LINE_4 &255, CLR_ODD_LINE_5 &255, CLR_EVEN_LINE_6 &255, CLR_ODD_LINE_7 &255
 db CLR_EVEN_LINE_0 &255, CLR_ODD_LINE_1 &255, CLR_EVEN_LINE_2 &255, CLR_ODD_LINE_3 &255, CLR_EVEN_LINE_4 &255, CLR_ODD_LINE_5 &255, CLR_EVEN_LINE_6 &255, CLR_ODD_LINE_7 &255
 db CLR_EVEN_LINE_0 &255, CLR_ODD_LINE_1 &255, CLR_EVEN_LINE_2 &255, CLR_ODD_LINE_3 &255, CLR_EVEN_LINE_4 &255, CLR_ODD_LINE_5 &255, CLR_EVEN_LINE_6 &255, CLR_ODD_LINE_7 &255
 db CLR_EVEN_LINE_0 &255, CLR_ODD_LINE_1 &255, CLR_EVEN_LINE_2 &255, CLR_ODD_LINE_3 &255, CLR_EVEN_LINE_4 &255, CLR_ODD_LINE_5 &255, CLR_EVEN_LINE_6 &255, CLR_ODD_LINE_7 &255
 db CLR_EVEN_LINE_0 &255, CLR_ODD_LINE_1 &255, CLR_EVEN_LINE_2 &255, CLR_ODD_LINE_3 &255, CLR_EVEN_LINE_4 &255, CLR_ODD_LINE_5 &255, CLR_EVEN_LINE_6 &255, CLR_ODD_LINE_7 &255
 db CLR_EVEN_LINE_0 &255, CLR_ODD_LINE_1 &255, CLR_EVEN_LINE_2 &255, CLR_ODD_LINE_3 &255, CLR_EVEN_LINE_4 &255, CLR_ODD_LINE_5 &255, CLR_EVEN_LINE_6 &255, CLR_ODD_LINE_7 &255
 db CLR_EVEN_LINE_0 &255, CLR_ODD_LINE_1 &255, CLR_EVEN_LINE_2 &255, CLR_ODD_LINE_3 &255, CLR_EVEN_LINE_4 &255, CLR_ODD_LINE_5 &255, CLR_EVEN_LINE_6 &255, CLR_ODD_LINE_7 &255
 db CLR_EVEN_LINE_0 &255, CLR_ODD_LINE_1 &255, CLR_EVEN_LINE_2 &255, CLR_ODD_LINE_3 &255, CLR_EVEN_LINE_4 &255, CLR_ODD_LINE_5 &255, CLR_EVEN_LINE_6 &255, CLR_ODD_LINE_7 &255
 db CLR_EVEN_LINE_0 &255, CLR_ODD_LINE_1 &255, CLR_EVEN_LINE_2 &255, CLR_ODD_LINE_3 &255, CLR_EVEN_LINE_4 &255, CLR_ODD_LINE_5 &255, CLR_EVEN_LINE_6 &255, CLR_ODD_LINE_7 &255
ALIGN $100
CLR_LINE_JMP_TAB_HI
 db CLR_EVEN_LINE_0 /256, CLR_ODD_LINE_1 /256, CLR_EVEN_LINE_2 /256, CLR_ODD_LINE_3 /256, CLR_EVEN_LINE_4 /256, CLR_ODD_LINE_5 /256, CLR_EVEN_LINE_6 /256, CLR_ODD_LINE_7 /256
 db CLR_EVEN_LINE_0 /256, CLR_ODD_LINE_1 /256, CLR_EVEN_LINE_2 /256, CLR_ODD_LINE_3 /256, CLR_EVEN_LINE_4 /256, CLR_ODD_LINE_5 /256, CLR_EVEN_LINE_6 /256, CLR_ODD_LINE_7 /256
 db CLR_EVEN_LINE_0 /256, CLR_ODD_LINE_1 /256, CLR_EVEN_LINE_2 /256, CLR_ODD_LINE_3 /256, CLR_EVEN_LINE_4 /256, CLR_ODD_LINE_5 /256, CLR_EVEN_LINE_6 /256, CLR_ODD_LINE_7 /256
 db CLR_EVEN_LINE_0 /256, CLR_ODD_LINE_1 /256, CLR_EVEN_LINE_2 /256, CLR_ODD_LINE_3 /256, CLR_EVEN_LINE_4 /256, CLR_ODD_LINE_5 /256, CLR_EVEN_LINE_6 /256, CLR_ODD_LINE_7 /256
 db CLR_EVEN_LINE_0 /256, CLR_ODD_LINE_1 /256, CLR_EVEN_LINE_2 /256, CLR_ODD_LINE_3 /256, CLR_EVEN_LINE_4 /256, CLR_ODD_LINE_5 /256, CLR_EVEN_LINE_6 /256, CLR_ODD_LINE_7 /256
 db CLR_EVEN_LINE_0 /256, CLR_ODD_LINE_1 /256, CLR_EVEN_LINE_2 /256, CLR_ODD_LINE_3 /256, CLR_EVEN_LINE_4 /256, CLR_ODD_LINE_5 /256, CLR_EVEN_LINE_6 /256, CLR_ODD_LINE_7 /256
 db CLR_EVEN_LINE_0 /256, CLR_ODD_LINE_1 /256, CLR_EVEN_LINE_2 /256, CLR_ODD_LINE_3 /256, CLR_EVEN_LINE_4 /256, CLR_ODD_LINE_5 /256, CLR_EVEN_LINE_6 /256, CLR_ODD_LINE_7 /256
 db CLR_EVEN_LINE_0 /256, CLR_ODD_LINE_1 /256, CLR_EVEN_LINE_2 /256, CLR_ODD_LINE_3 /256, CLR_EVEN_LINE_4 /256, CLR_ODD_LINE_5 /256, CLR_EVEN_LINE_6 /256, CLR_ODD_LINE_7 /256
 db CLR_EVEN_LINE_0 /256, CLR_ODD_LINE_1 /256, CLR_EVEN_LINE_2 /256, CLR_ODD_LINE_3 /256, CLR_EVEN_LINE_4 /256, CLR_ODD_LINE_5 /256, CLR_EVEN_LINE_6 /256, CLR_ODD_LINE_7 /256
 db CLR_EVEN_LINE_0 /256, CLR_ODD_LINE_1 /256, CLR_EVEN_LINE_2 /256, CLR_ODD_LINE_3 /256, CLR_EVEN_LINE_4 /256, CLR_ODD_LINE_5 /256, CLR_EVEN_LINE_6 /256, CLR_ODD_LINE_7 /256
 db CLR_EVEN_LINE_0 /256, CLR_ODD_LINE_1 /256, CLR_EVEN_LINE_2 /256, CLR_ODD_LINE_3 /256, CLR_EVEN_LINE_4 /256, CLR_ODD_LINE_5 /256, CLR_EVEN_LINE_6 /256, CLR_ODD_LINE_7 /256
 db CLR_EVEN_LINE_0 /256, CLR_ODD_LINE_1 /256, CLR_EVEN_LINE_2 /256, CLR_ODD_LINE_3 /256, CLR_EVEN_LINE_4 /256, CLR_ODD_LINE_5 /256, CLR_EVEN_LINE_6 /256, CLR_ODD_LINE_7 /256
 db CLR_EVEN_LINE_0 /256, CLR_ODD_LINE_1 /256, CLR_EVEN_LINE_2 /256, CLR_ODD_LINE_3 /256, CLR_EVEN_LINE_4 /256, CLR_ODD_LINE_5 /256, CLR_EVEN_LINE_6 /256, CLR_ODD_LINE_7 /256
 db CLR_EVEN_LINE_0 /256, CLR_ODD_LINE_1 /256, CLR_EVEN_LINE_2 /256, CLR_ODD_LINE_3 /256, CLR_EVEN_LINE_4 /256, CLR_ODD_LINE_5 /256, CLR_EVEN_LINE_6 /256, CLR_ODD_LINE_7 /256
 db CLR_EVEN_LINE_0 /256, CLR_ODD_LINE_1 /256, CLR_EVEN_LINE_2 /256, CLR_ODD_LINE_3 /256, CLR_EVEN_LINE_4 /256, CLR_ODD_LINE_5 /256, CLR_EVEN_LINE_6 /256, CLR_ODD_LINE_7 /256
 db CLR_EVEN_LINE_0 /256, CLR_ODD_LINE_1 /256, CLR_EVEN_LINE_2 /256, CLR_ODD_LINE_3 /256, CLR_EVEN_LINE_4 /256, CLR_ODD_LINE_5 /256, CLR_EVEN_LINE_6 /256, CLR_ODD_LINE_7 /256
 db CLR_EVEN_LINE_0 /256, CLR_ODD_LINE_1 /256, CLR_EVEN_LINE_2 /256, CLR_ODD_LINE_3 /256, CLR_EVEN_LINE_4 /256, CLR_ODD_LINE_5 /256, CLR_EVEN_LINE_6 /256, CLR_ODD_LINE_7 /256
 db CLR_EVEN_LINE_0 /256, CLR_ODD_LINE_1 /256, CLR_EVEN_LINE_2 /256, CLR_ODD_LINE_3 /256, CLR_EVEN_LINE_4 /256, CLR_ODD_LINE_5 /256, CLR_EVEN_LINE_6 /256, CLR_ODD_LINE_7 /256
 db CLR_EVEN_LINE_0 /256, CLR_ODD_LINE_1 /256, CLR_EVEN_LINE_2 /256, CLR_ODD_LINE_3 /256, CLR_EVEN_LINE_4 /256, CLR_ODD_LINE_5 /256, CLR_EVEN_LINE_6 /256, CLR_ODD_LINE_7 /256
 db CLR_EVEN_LINE_0 /256, CLR_ODD_LINE_1 /256, CLR_EVEN_LINE_2 /256, CLR_ODD_LINE_3 /256, CLR_EVEN_LINE_4 /256, CLR_ODD_LINE_5 /256, CLR_EVEN_LINE_6 /256, CLR_ODD_LINE_7 /256
 db CLR_EVEN_LINE_0 /256, CLR_ODD_LINE_1 /256, CLR_EVEN_LINE_2 /256, CLR_ODD_LINE_3 /256, CLR_EVEN_LINE_4 /256, CLR_ODD_LINE_5 /256, CLR_EVEN_LINE_6 /256, CLR_ODD_LINE_7 /256
 db CLR_EVEN_LINE_0 /256, CLR_ODD_LINE_1 /256, CLR_EVEN_LINE_2 /256, CLR_ODD_LINE_3 /256, CLR_EVEN_LINE_4 /256, CLR_ODD_LINE_5 /256, CLR_EVEN_LINE_6 /256, CLR_ODD_LINE_7 /256
 db CLR_EVEN_LINE_0 /256, CLR_ODD_LINE_1 /256, CLR_EVEN_LINE_2 /256, CLR_ODD_LINE_3 /256, CLR_EVEN_LINE_4 /256, CLR_ODD_LINE_5 /256, CLR_EVEN_LINE_6 /256, CLR_ODD_LINE_7 /256
 db CLR_EVEN_LINE_0 /256, CLR_ODD_LINE_1 /256, CLR_EVEN_LINE_2 /256, CLR_ODD_LINE_3 /256, CLR_EVEN_LINE_4 /256, CLR_ODD_LINE_5 /256, CLR_EVEN_LINE_6 /256, CLR_ODD_LINE_7 /256
 db CLR_EVEN_LINE_0 /256, CLR_ODD_LINE_1 /256, CLR_EVEN_LINE_2 /256, CLR_ODD_LINE_3 /256, CLR_EVEN_LINE_4 /256, CLR_ODD_LINE_5 /256, CLR_EVEN_LINE_6 /256, CLR_ODD_LINE_7 /256
 db CLR_EVEN_LINE_0 /256, CLR_ODD_LINE_1 /256, CLR_EVEN_LINE_2 /256, CLR_ODD_LINE_3 /256, CLR_EVEN_LINE_4 /256, CLR_ODD_LINE_5 /256, CLR_EVEN_LINE_6 /256, CLR_ODD_LINE_7 /256

ALIGN $100

car_rot_00_01
 DW 14336
 DW 14336
 DW 14336
 DW 14336
 DW 14336
 DW 14336
 DW 14336
 DW 0
car_rot_00_02
 DW 7168
 DW 7168
 DW 7168
 DW 7168
 DW 7168
 DW 7168
 DW 7168
 DW 0
car_rot_00_03
 DW 3584
 DW 3584
 DW 3584
 DW 3584
 DW 3584
 DW 3584
 DW 3584
 DW 0
car_rot_00_04
 DW 1792
 DW 1792
 DW 1792
 DW 1792
 DW 1792
 DW 1792
 DW 1792
 DW 0
car_rot_00_05
 DW 896
 DW 896
 DW 896
 DW 896
 DW 896
 DW 896
 DW 896
 DW 0
car_rot_00_06
 DW 448
 DW 448
 DW 448
 DW 448
 DW 448
 DW 448
 DW 448
 DW 0
car_rot_00_07
 DW 224
 DW 224
 DW 224
 DW 224
 DW 224
 DW 224
 DW 224
 DW 0
car_rot_00_08
 DW 112
 DW 112
 DW 112
 DW 112
 DW 112
 DW 112
 DW 112
 DW 0

car_rot_01_01
 DW 6144
 DW 7168
 DW 15360
 DW 14336
 DW 30720
 DW 28672
 DW 12288
 DW 0
car_rot_01_02
 DW 3072
 DW 3584
 DW 7680
 DW 7168
 DW 15360
 DW 14336
 DW 6144
 DW 0
car_rot_01_03
 DW 1536
 DW 1792
 DW 3840
 DW 3584
 DW 7680
 DW 7168
 DW 3072
 DW 0
car_rot_01_04
 DW 768
 DW 896
 DW 1920
 DW 1792
 DW 3840
 DW 3584
 DW 1536
 DW 0
car_rot_01_05
 DW 384
 DW 448
 DW 960
 DW 896
 DW 1920
 DW 1792
 DW 768
 DW 0
car_rot_01_06
 DW 192
 DW 224
 DW 480
 DW 448
 DW 960
 DW 896
 DW 384
 DW 0
car_rot_01_07
 DW 96
 DW 112
 DW 240
 DW 224
 DW 480
 DW 448
 DW 192
 DW 0
car_rot_01_08
 DW 48
 DW 56
 DW 120
 DW 112
 DW 240
 DW 224
 DW 96
 DW 0

car_rot_02_01
 DW 2048
 DW 7168
 DW 15872
 DW 31744
 DW 63488
 DW 28672
 DW 8192
 DW 0
car_rot_02_02
 DW 1024
 DW 3584
 DW 7936
 DW 15872
 DW 31744
 DW 14336
 DW 4096
 DW 0
car_rot_02_03
 DW 512
 DW 1792
 DW 3968
 DW 7936
 DW 15872
 DW 7168
 DW 2048
 DW 0
car_rot_02_04
 DW 256
 DW 896
 DW 1984
 DW 3968
 DW 7936
 DW 3584
 DW 1024
 DW 0
car_rot_02_05
 DW 128
 DW 448
 DW 992
 DW 1984
 DW 3968
 DW 1792
 DW 512
 DW 0
car_rot_02_06
 DW 64
 DW 224
 DW 496
 DW 992
 DW 1984
 DW 896
 DW 256
 DW 0
car_rot_02_07
 DW 32
 DW 112
 DW 248
 DW 496
 DW 992
 DW 448
 DW 128
 DW 0
car_rot_02_08
 DW 16
 DW 56
 DW 124
 DW 248
 DW 496
 DW 224
 DW 64
 DW 0

car_rot_03_01
 DW 0
 DW 3072
 DW 15872
 DW 65024
 DW 63488
 DW 24576
 DW 0
 DW 0
car_rot_03_02
 DW 0
 DW 1536
 DW 7936
 DW 32512
 DW 31744
 DW 12288
 DW 0
 DW 0
car_rot_03_03
 DW 0
 DW 768
 DW 3968
 DW 16256
 DW 15872
 DW 6144
 DW 0
 DW 0
car_rot_03_04
 DW 0
 DW 384
 DW 1984
 DW 8128
 DW 7936
 DW 3072
 DW 0
 DW 0
car_rot_03_05
 DW 0
 DW 192
 DW 992
 DW 4064
 DW 3968
 DW 1536
 DW 0
 DW 0
car_rot_03_06
 DW 0
 DW 96
 DW 496
 DW 2032
 DW 1984
 DW 768
 DW 0
 DW 0
car_rot_03_07
 DW 0
 DW 48
 DW 248
 DW 1016
 DW 992
 DW 384
 DW 0
 DW 0
car_rot_03_08
 DW 0
 DW 24
 DW 124
 DW 508
 DW 496
 DW 192
 DW 0
 DW 0

car_rot_04_01
 DW 0
 DW 0
 DW 65024
 DW 65024
 DW 65024
 DW 0
 DW 0
 DW 0
car_rot_04_02
 DW 0
 DW 0
 DW 32512
 DW 32512
 DW 32512
 DW 0
 DW 0
 DW 0
car_rot_04_03
 DW 0
 DW 0
 DW 16256
 DW 16256
 DW 16256
 DW 0
 DW 0
 DW 0
car_rot_04_04
 DW 0
 DW 0
 DW 8128
 DW 8128
 DW 8128
 DW 0
 DW 0
 DW 0
car_rot_04_05
 DW 0
 DW 0
 DW 4064
 DW 4064
 DW 4064
 DW 0
 DW 0
 DW 0
car_rot_04_06
 DW 0
 DW 0
 DW 2032
 DW 2032
 DW 2032
 DW 0
 DW 0
 DW 0
car_rot_04_07
 DW 0
 DW 0
 DW 1016
 DW 1016
 DW 1016
 DW 0
 DW 0
 DW 0
car_rot_04_08
 DW 0
 DW 0
 DW 508
 DW 508
 DW 508
 DW 0
 DW 0
 DW 0

car_rot_05_01
 DW 0
 DW 24576
 DW 63488
 DW 65024
 DW 15872
 DW 3072
 DW 0
 DW 0
car_rot_05_02
 DW 0
 DW 12288
 DW 31744
 DW 32512
 DW 7936
 DW 1536
 DW 0
 DW 0
car_rot_05_03
 DW 0
 DW 6144
 DW 15872
 DW 16256
 DW 3968
 DW 768
 DW 0
 DW 0
car_rot_05_04
 DW 0
 DW 3072
 DW 7936
 DW 8128
 DW 1984
 DW 384
 DW 0
 DW 0
car_rot_05_05
 DW 0
 DW 1536
 DW 3968
 DW 4064
 DW 992
 DW 192
 DW 0
 DW 0
car_rot_05_06
 DW 0
 DW 768
 DW 1984
 DW 2032
 DW 496
 DW 96
 DW 0
 DW 0
car_rot_05_07
 DW 0
 DW 384
 DW 992
 DW 1016
 DW 248
 DW 48
 DW 0
 DW 0
car_rot_05_08
 DW 0
 DW 192
 DW 496
 DW 508
 DW 124
 DW 24
 DW 0
 DW 0

car_rot_06_01
 DW 8192
 DW 28672
 DW 63488
 DW 31744
 DW 15872
 DW 7168
 DW 2048
 DW 0
car_rot_06_02
 DW 4096
 DW 14336
 DW 31744
 DW 15872
 DW 7936
 DW 3584
 DW 1024
 DW 0
car_rot_06_03
 DW 2048
 DW 7168
 DW 15872
 DW 7936
 DW 3968
 DW 1792
 DW 512
 DW 0
car_rot_06_04
 DW 1024
 DW 3584
 DW 7936
 DW 3968
 DW 1984
 DW 896
 DW 256
 DW 0
car_rot_06_05
 DW 512
 DW 1792
 DW 3968
 DW 1984
 DW 992
 DW 448
 DW 128
 DW 0
car_rot_06_06
 DW 256
 DW 896
 DW 1984
 DW 992
 DW 496
 DW 224
 DW 64
 DW 0
car_rot_06_07
 DW 128
 DW 448
 DW 992
 DW 496
 DW 248
 DW 112
 DW 32
 DW 0
car_rot_06_08
 DW 64
 DW 224
 DW 496
 DW 248
 DW 124
 DW 56
 DW 16
 DW 0

car_rot_07_01
 DW 12288
 DW 28672
 DW 30720
 DW 14336
 DW 15360
 DW 7168
 DW 6144
 DW 0
car_rot_07_02
 DW 6144
 DW 14336
 DW 15360
 DW 7168
 DW 7680
 DW 3584
 DW 3072
 DW 0
car_rot_07_03
 DW 3072
 DW 7168
 DW 7680
 DW 3584
 DW 3840
 DW 1792
 DW 1536
 DW 0
car_rot_07_04
 DW 1536
 DW 3584
 DW 3840
 DW 1792
 DW 1920
 DW 896
 DW 768
 DW 0
car_rot_07_05
 DW 768
 DW 1792
 DW 1920
 DW 896
 DW 960
 DW 448
 DW 384
 DW 0
car_rot_07_06
 DW 384
 DW 896
 DW 960
 DW 448
 DW 480
 DW 224
 DW 192
 DW 0
car_rot_07_07
 DW 192
 DW 448
 DW 480
 DW 224
 DW 240
 DW 112
 DW 96
 DW 0
car_rot_07_08
 DW 96
 DW 224
 DW 240
 DW 112
 DW 120
 DW 56
 DW 48
 DW 0

car_rot_08_01
 DW 14336
 DW 14336
 DW 14336
 DW 14336
 DW 14336
 DW 14336
 DW 14336
 DW 0
car_rot_08_02
 DW 7168
 DW 7168
 DW 7168
 DW 7168
 DW 7168
 DW 7168
 DW 7168
 DW 0
car_rot_08_03
 DW 3584
 DW 3584
 DW 3584
 DW 3584
 DW 3584
 DW 3584
 DW 3584
 DW 0
car_rot_08_04
 DW 1792
 DW 1792
 DW 1792
 DW 1792
 DW 1792
 DW 1792
 DW 1792
 DW 0
car_rot_08_05
 DW 896
 DW 896
 DW 896
 DW 896
 DW 896
 DW 896
 DW 896
 DW 0
car_rot_08_06
 DW 448
 DW 448
 DW 448
 DW 448
 DW 448
 DW 448
 DW 448
 DW 0
car_rot_08_07
 DW 224
 DW 224
 DW 224
 DW 224
 DW 224
 DW 224
 DW 224
 DW 0
car_rot_08_08
 DW 112
 DW 112
 DW 112
 DW 112
 DW 112
 DW 112
 DW 112
 DW 0

car_rot_09_01
 DW 6144
 DW 7168
 DW 15360
 DW 14336
 DW 30720
 DW 28672
 DW 12288
 DW 0
car_rot_09_02
 DW 3072
 DW 3584
 DW 7680
 DW 7168
 DW 15360
 DW 14336
 DW 6144
 DW 0
car_rot_09_03
 DW 1536
 DW 1792
 DW 3840
 DW 3584
 DW 7680
 DW 7168
 DW 3072
 DW 0
car_rot_09_04
 DW 768
 DW 896
 DW 1920
 DW 1792
 DW 3840
 DW 3584
 DW 1536
 DW 0
car_rot_09_05
 DW 384
 DW 448
 DW 960
 DW 896
 DW 1920
 DW 1792
 DW 768
 DW 0
car_rot_09_06
 DW 192
 DW 224
 DW 480
 DW 448
 DW 960
 DW 896
 DW 384
 DW 0
car_rot_09_07
 DW 96
 DW 112
 DW 240
 DW 224
 DW 480
 DW 448
 DW 192
 DW 0
car_rot_09_08
 DW 48
 DW 56
 DW 120
 DW 112
 DW 240
 DW 224
 DW 96
 DW 0

car_rot_10_01
 DW 2048
 DW 7168
 DW 15872
 DW 31744
 DW 63488
 DW 28672
 DW 8192
 DW 0
car_rot_10_02
 DW 1024
 DW 3584
 DW 7936
 DW 15872
 DW 31744
 DW 14336
 DW 4096
 DW 0
car_rot_10_03
 DW 512
 DW 1792
 DW 3968
 DW 7936
 DW 15872
 DW 7168
 DW 2048
 DW 0
car_rot_10_04
 DW 256
 DW 896
 DW 1984
 DW 3968
 DW 7936
 DW 3584
 DW 1024
 DW 0
car_rot_10_05
 DW 128
 DW 448
 DW 992
 DW 1984
 DW 3968
 DW 1792
 DW 512
 DW 0
car_rot_10_06
 DW 64
 DW 224
 DW 496
 DW 992
 DW 1984
 DW 896
 DW 256
 DW 0
car_rot_10_07
 DW 32
 DW 112
 DW 248
 DW 496
 DW 992
 DW 448
 DW 128
 DW 0
car_rot_10_08
 DW 16
 DW 56
 DW 124
 DW 248
 DW 496
 DW 224
 DW 64
 DW 0

car_rot_11_01
 DW 0
 DW 3072
 DW 15872
 DW 65024
 DW 63488
 DW 24576
 DW 0
 DW 0
car_rot_11_02
 DW 0
 DW 1536
 DW 7936
 DW 32512
 DW 31744
 DW 12288
 DW 0
 DW 0
car_rot_11_03
 DW 0
 DW 768
 DW 3968
 DW 16256
 DW 15872
 DW 6144
 DW 0
 DW 0
car_rot_11_04
 DW 0
 DW 384
 DW 1984
 DW 8128
 DW 7936
 DW 3072
 DW 0
 DW 0
car_rot_11_05
 DW 0
 DW 192
 DW 992
 DW 4064
 DW 3968
 DW 1536
 DW 0
 DW 0
car_rot_11_06
 DW 0
 DW 96
 DW 496
 DW 2032
 DW 1984
 DW 768
 DW 0
 DW 0
car_rot_11_07
 DW 0
 DW 48
 DW 248
 DW 1016
 DW 992
 DW 384
 DW 0
 DW 0
car_rot_11_08
 DW 0
 DW 24
 DW 124
 DW 508
 DW 496
 DW 192
 DW 0
 DW 0

car_rot_12_01
 DW 0
 DW 0
 DW 65024
 DW 65024
 DW 65024
 DW 0
 DW 0
 DW 0
car_rot_12_02
 DW 0
 DW 0
 DW 32512
 DW 32512
 DW 32512
 DW 0
 DW 0
 DW 0
car_rot_12_03
 DW 0
 DW 0
 DW 16256
 DW 16256
 DW 16256
 DW 0
 DW 0
 DW 0
car_rot_12_04
 DW 0
 DW 0
 DW 8128
 DW 8128
 DW 8128
 DW 0
 DW 0
 DW 0
car_rot_12_05
 DW 0
 DW 0
 DW 4064
 DW 4064
 DW 4064
 DW 0
 DW 0
 DW 0
car_rot_12_06
 DW 0
 DW 0
 DW 2032
 DW 2032
 DW 2032
 DW 0
 DW 0
 DW 0
car_rot_12_07
 DW 0
 DW 0
 DW 1016
 DW 1016
 DW 1016
 DW 0
 DW 0
 DW 0
car_rot_12_08
 DW 0
 DW 0
 DW 508
 DW 508
 DW 508
 DW 0
 DW 0
 DW 0

car_rot_13_01
 DW 0
 DW 24576
 DW 63488
 DW 65024
 DW 15872
 DW 3072
 DW 0
 DW 0
car_rot_13_02
 DW 0
 DW 12288
 DW 31744
 DW 32512
 DW 7936
 DW 1536
 DW 0
 DW 0
car_rot_13_03
 DW 0
 DW 6144
 DW 15872
 DW 16256
 DW 3968
 DW 768
 DW 0
 DW 0
car_rot_13_04
 DW 0
 DW 3072
 DW 7936
 DW 8128
 DW 1984
 DW 384
 DW 0
 DW 0
car_rot_13_05
 DW 0
 DW 1536
 DW 3968
 DW 4064
 DW 992
 DW 192
 DW 0
 DW 0
car_rot_13_06
 DW 0
 DW 768
 DW 1984
 DW 2032
 DW 496
 DW 96
 DW 0
 DW 0
car_rot_13_07
 DW 0
 DW 384
 DW 992
 DW 1016
 DW 248
 DW 48
 DW 0
 DW 0
car_rot_13_08
 DW 0
 DW 192
 DW 496
 DW 508
 DW 124
 DW 24
 DW 0
 DW 0

car_rot_14_01
 DW 8192
 DW 28672
 DW 63488
 DW 31744
 DW 15872
 DW 7168
 DW 2048
 DW 0
car_rot_14_02
 DW 4096
 DW 14336
 DW 31744
 DW 15872
 DW 7936
 DW 3584
 DW 1024
 DW 0
car_rot_14_03
 DW 2048
 DW 7168
 DW 15872
 DW 7936
 DW 3968
 DW 1792
 DW 512
 DW 0
car_rot_14_04
 DW 1024
 DW 3584
 DW 7936
 DW 3968
 DW 1984
 DW 896
 DW 256
 DW 0
car_rot_14_05
 DW 512
 DW 1792
 DW 3968
 DW 1984
 DW 992
 DW 448
 DW 128
 DW 0
car_rot_14_06
 DW 256
 DW 896
 DW 1984
 DW 992
 DW 496
 DW 224
 DW 64
 DW 0
car_rot_14_07
 DW 128
 DW 448
 DW 992
 DW 496
 DW 248
 DW 112
 DW 32
 DW 0
car_rot_14_08
 DW 64
 DW 224
 DW 496
 DW 248
 DW 124
 DW 56
 DW 16
 DW 0

car_rot_15_01
 DW 12288
 DW 28672
 DW 30720
 DW 14336
 DW 15360
 DW 7168
 DW 6144
 DW 0
car_rot_15_02
 DW 6144
 DW 14336
 DW 15360
 DW 7168
 DW 7680
 DW 3584
 DW 3072
 DW 0
car_rot_15_03
 DW 3072
 DW 7168
 DW 7680
 DW 3584
 DW 3840
 DW 1792
 DW 1536
 DW 0
car_rot_15_04
 DW 1536
 DW 3584
 DW 3840
 DW 1792
 DW 1920
 DW 896
 DW 768
 DW 0
car_rot_15_05
 DW 768
 DW 1792
 DW 1920
 DW 896
 DW 960
 DW 448
 DW 384
 DW 0
car_rot_15_06
 DW 384
 DW 896
 DW 960
 DW 448
 DW 480
 DW 224
 DW 192
 DW 0
car_rot_15_07
 DW 192
 DW 448
 DW 480
 DW 224
 DW 240
 DW 112
 DW 96
 DW 0
car_rot_15_08
 DW 96
 DW 224
 DW 240
 DW 112
 DW 120
 DW 56
 DW 48
 DW 0

ends:           dw 0

;Added support for "@label" half-arsed local labels. Zeus has procedures to support proper local labels, with nested
;    namespaces, but to help support legacy source-code it will also treat symbols declared with "@" as "local" to the
;    last declared symbol... please use proc/pend instead of this ghastly neolithic bodge in new sources.
;
;      Here is an example of this, but please don't use it in new code.
;
;      Print     push hl
;      @Lp       nop             ; Declares the symbol "Print.Lp"
;                call @Lp        ; Calls "Print.Lp"
;                pop hl
;                ret
;
;      PrintStr  push hl
;      @Lp       nop             ; Declares the symbol "PrintStr.Lp"
;                call @Lp        ; Calls "PrintStr.Lp"
;                pop hl
;                ret
;
;     Instead do this:
;
;     Print      proc
;     Lp         nop             ; Declares "Print.LP"
;                pend            ; or use retp to plant the "RET"
;
;     PrintStr   proc
;     Lp         nop               ; Declares "PrintStr.LP"
;                call PrintStr.Lp  ; Calls the Lp in the procedure Print
;                call Print.Lp     ; Calls our local "Lp"
;                pend
