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

 CALL DELAY

 LD A, 1
 OUT (254),A

 LD A, (sttx)
 LD E,A
 LD A, (stty)
 LD C,A
 CALL CLEAR_1624

 LD E,151
 LD C,151
 CALL CLEAR_1624

 LD A, 2
 OUT (254),A

; LD A, (endy)
; LD E,A
; LD A, (endx)
; LD C,A

 LD A, 3
 OUT (254),A

 CALL MOVE_POINTS

 LD A, 5
 OUT (254),A

; LD A, (endy)
; LD E,A
; LD A, (endx)
; LD C,A
; LD HL,SP16160300

 LD HL,TEST_SPRITE
 LD A, (stty)
 LD E,A
 LD A, (sttx)
 LD C,A
 CALL SPRITE_SHIFT_LINE_OR_1624

 LD HL,TEST_SPRITE
 LD E,151
 LD C,151
 CALL SPRITE_SHIFT_LINE_OR_1624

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

TEST_SPRITE
 DEFW %1111111111111111
 DEFW %1000000000000001
 DEFW %1011100100111001
 DEFW %1010101100001001
 DEFW %1010100100111001
 DEFW %1010100100100001
 DEFW %1011101110111001
 DEFW %1000000000000001
 DEFW %1000000000000001
 DEFW %1011101010111001
 DEFW %1000101010100001
 DEFW %1011101110111001
 DEFW %1000100010001001
 DEFW %1011100010111001
 DEFW %1000001000000101
 DEFW %1111111111111111

sttx defb 12
stty defb 18
endx defb 89
endy defb 104
sdx defb 1
sdy defb 0 ;1
edx defb 0 ;1
edy defb 1

px defb 100
py defb 150

DELAY   PROC
        LD B,255
_LOOP:
                LD A, 1
                OUT (254), A
                INC A
                OUT (254), A
                DJNZ _LOOP
                RET
ENDP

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

SPRITE_SHIFT_LINE_OR_1624_LEFT_RIGHT MACRO () ;SP=SPRITE / HL=SCREEN / BC=OR_TAB
        POP     DE      ;SPRITE

        LD      C, E    ;SETUP OR_TAB_LO
        LD      A, (BC) ;GET OR_TAB_LO
        INC     B       ;POINT TO OR_TAB_HI
        OR      A, (HL) ;OR WITH SCREEN
        LD      (HL), A ;PUT SCREEN

        INC     L       ;NEXT HOR SCREEN POS
;        LD      C, E    ;SETUP OR_TAB_LO
        LD      A, (BC) ;GET OR_TAB_HI
        DEC     B       ;POINT TO OR_TAB_LO
        OR      A, (HL) ;OR WITH SCREEN
        LD      E, A    ;LD      (HL), A ;PUT SCREEN - USE EX AF,AF? USE D?

        LD      C, D    ;SETUP OR_TAB_LO
        LD      A, (BC) ;GET OR_TAB_LO
        INC     B       ;POINT TO OR_TAB_HI
        OR      A, E    ;OR      A, (HL) ;OR WITH SCREEN - USE AF? USE D?
        LD      (HL), A ;PUT SCREEN

        INC     L       ;NEXT HOR SCREEN POS
;        LD      C, D    ;SETUP OR_TAB_LO
        LD      A, (BC) ;GET OR_TAB_HI
        OR      A, (HL) ;OR WITH SCREEN
        LD      (HL), A ;PUT SCREEN

        INC H
        POP     DE      ;SPRITE

        LD      C, D    ;SETUP OR_TAB_LO
        LD      A, (BC) ;GET OR_TAB_HI
        DEC     B       ;POINT TO OR_TAB_LO
        OR      A, (HL) ;OR WITH SCREEN
        LD      (HL), A ;PUT SCREEN

        DEC     L       ;PREV HOR SCREEN POS
;        LD      C, E    ;SETUP OR_TAB_LO
        LD      A, (BC) ;GET OR_TAB_LO
        INC     B       ;POINT TO OR_TAB_HI
        OR      A, (HL) ;OR WITH SCREEN
        LD      D, A    ;LD      (HL), A ;PUT SCREEN - USE EX AF,AF? USE D?

        LD      C, E    ;SETUP OR_TAB_LO
        LD      A, (BC) ;GET OR_TAB_LO
        DEC     B       ;POINT TO OR_TAB_LO
        OR      A, D    ;OR      A, (HL) ;OR WITH SCREEN - USE AF? USE D?
        LD      (HL), A ;PUT SCREEN

        DEC     L       ;NEXT HOR SCREEN POS
;        LD      C, D    ;SETUP OR_TAB_LO
        LD      A, (BC) ;GET OR_TAB_LO
        OR      A, (HL) ;OR WITH SCREEN
        LD      (HL), A ;PUT SCREEN
ENDM

SPRITE_SHIFT_LINE_OR_1624_EVEN MACRO ()
                LD D, HIGH ScrBufEvenH  ;SCREEN V TABLE HI
;                LD E, IXH               ;VPOS
                LD A, (DE)              ;V TABLE HI
                LD H, A
                INC D
                LD A, (DE)              ;V TABLE LO
                ADD A, IXL              ;V TABLE LO + HOR BYTE POS
                LD L, A                 ;HL = SCREEN ADDRESS
ENDM

SPRITE_SHIFT_LINE_OR_1624_ODD MACRO ()
                LD D, HIGH ScrBufOddH  ;SCREEN V TABLE HI
                LD A, (DE)              ;V TABLE HI
                LD H, A
                INC D
                LD A, (DE)              ;V TABLE LO
                ADD A, IXL              ;V TABLE LO + HOR BYTE POS
                LD L, A                 ;HL = SCREEN ADDRESS
ENDM

SPRITE_SHIFT_LINE_OR_1624_RIGHT_LEFT MACRO () ;SP=SPRITE / HL=SCREEN / BC=OR_TAB
        POP     DE      ;SPRITE

        LD      C, E    ;SETUP OR_TAB_LO
        LD      A, (BC) ;GET OR_TAB_LO
        INC     B       ;POINT TO OR_TAB_HI
        OR      A, (HL) ;OR WITH SCREEN
        LD      (HL), A ;PUT SCREEN

        INC     L       ;NEXT HOR SCREEN POS
;        LD      C, E    ;SETUP OR_TAB_LO
        LD      A, (BC) ;GET OR_TAB_HI
        DEC     B       ;POINT TO OR_TAB_LO
        OR      A, (HL) ;OR WITH SCREEN
        LD      E, A    ;LD      (HL), A ;PUT SCREEN - USE EX AF,AF? USE D?

        LD      C, D    ;SETUP OR_TAB_LO
        LD      A, (BC) ;GET OR_TAB_LO
        INC     B       ;POINT TO OR_TAB_HI
        OR      A, E    ;OR      A, (HL) ;OR WITH SCREEN - USE AF? USE D?
        LD      (HL), A ;PUT SCREEN

        INC     L       ;NEXT HOR SCREEN POS
;        LD      C, D    ;SETUP OR_TAB_LO
        LD      A, (BC) ;GET OR_TAB_HI
        OR      A, (HL) ;OR WITH SCREEN
        LD      (HL), A ;PUT SCREEN

        INC H
        POP     DE      ;SPRITE

        LD      C, D    ;SETUP OR_TAB_LO
        LD      A, (BC) ;GET OR_TAB_HI
        DEC     B       ;POINT TO OR_TAB_LO
        OR      A, (HL) ;OR WITH SCREEN
        LD      (HL), A ;PUT SCREEN

        DEC     L       ;PREV HOR SCREEN POS
;        LD      C, E    ;SETUP OR_TAB_LO
        LD      A, (BC) ;GET OR_TAB_LO
        INC     B       ;POINT TO OR_TAB_HI
        OR      A, (HL) ;OR WITH SCREEN
        LD      D, A    ;LD      (HL), A ;PUT SCREEN - USE EX AF,AF? USE D?

        LD      C, E    ;SETUP OR_TAB_LO
        LD      A, (BC) ;GET OR_TAB_LO
        DEC     B       ;POINT TO OR_TAB_LO
        OR      A, D    ;OR      A, (HL) ;OR WITH SCREEN - USE AF? USE D?
        LD      (HL), A ;PUT SCREEN

        DEC     L       ;NEXT HOR SCREEN POS
;        LD      C, D    ;SETUP OR_TAB_LO
        LD      A, (BC) ;GET OR_TAB_LO
        OR      A, (HL) ;OR WITH SCREEN
        LD      (HL), A ;PUT SCREEN
ENDM

SPRITE_SHIFT_LINE_OR_1624_LEFT MACRO () ;SP=SPRITE / HL=SCREEN / BC=OR_TAB
        POP     DE      ;SPRITE

        LD      C, E    ;SETUP OR_TAB_LO
        LD      A, (BC) ;GET OR_TAB_LO
        INC     B       ;POINT TO OR_TAB_HI
        OR      A, (HL) ;OR WITH SCREEN
        LD      (HL), A ;PUT SCREEN

        INC     L       ;NEXT HOR SCREEN POS
;        LD      C, E    ;SETUP OR_TAB_LO
        LD      A, (BC) ;GET OR_TAB_HI
        DEC     B       ;POINT TO OR_TAB_LO
        OR      A, (HL) ;OR WITH SCREEN
        LD      E, A    ;LD      (HL), A ;PUT SCREEN - USE EX AF,AF? USE D?

        LD      C, D    ;SETUP OR_TAB_LO
        LD      A, (BC) ;GET OR_TAB_LO
        INC     B       ;POINT TO OR_TAB_HI
        OR      A, E    ;OR      A, (HL) ;OR WITH SCREEN - USE AF? USE D?
        LD      (HL), A ;PUT SCREEN

        INC     L       ;NEXT HOR SCREEN POS
;        LD      C, D    ;SETUP OR_TAB_LO
        LD      A, (BC) ;GET OR_TAB_HI
        OR      A, (HL) ;OR WITH SCREEN
        LD      (HL), A ;PUT SCREEN
ENDM

;        INC H

SPRITE_SHIFT_LINE_OR_1624_RIGHT MACRO () ;SP=SPRITE / HL=SCREEN / BC=OR_TAB
        POP     DE      ;SPRITE

        LD      C, e    ;SETUP OR_TAB_LO
        LD      A, (BC) ;GET OR_TAB_HI
        DEC     B       ;POINT TO OR_TAB_LO
        OR      A, (HL) ;OR WITH SCREEN
        LD      (HL), A ;PUT SCREEN

        INC     L       ;PREV HOR SCREEN POS
;        LD      C, E    ;SETUP OR_TAB_LO
        LD      A, (BC) ;GET OR_TAB_LO
        INC     B       ;POINT TO OR_TAB_HI
        OR      A, (HL) ;OR WITH SCREEN
        LD      e, A    ;LD      (HL), A ;PUT SCREEN - USE EX AF,AF? USE D?

        LD      C, d    ;SETUP OR_TAB_LO
        LD      A, (BC) ;GET OR_TAB_LO
        DEC     B       ;POINT TO OR_TAB_LO
        OR      A, e    ;OR      A, (HL) ;OR WITH SCREEN - USE AF? USE D?
        LD      (HL), A ;PUT SCREEN

        INC     L       ;NEXT HOR SCREEN POS
;        LD      C, D    ;SETUP OR_TAB_LO
        LD      A, (BC) ;GET OR_TAB_LO
        OR      A, (HL) ;OR WITH SCREEN
        LD      (HL), A ;PUT SCREEN
ENDM

SPRITE_SHIFT_LINE_OR_1624 PROC ;E=VER / C=HOR / HL=SPRITE

                LD  B, HIGH ScrBufY                 ;HOR BYTES
                LD  A, (BC)                         ;E=HOR BYTE POS
                LD  IXL, A
                INC B ;LD  B, HIGH OR_TAB                  ;TABLE OF POINTERS TO ORA SHIFT TABLE POINTERS?
                LD  A, (BC)
                LD  B, A                            ;OR TABLE HI POINTER?

                SRL E
                JP  C, ODD_1

;IXL=HOR / IXH=VER / HL=SPRITE

EVEN_1          LD  (STACK_EVEN_1+1), SP     ; store sp
                LD  SP, HL              ;SP = SPRITE ADDRESS

                LD IXH, E               ;VPOS
                SPRITE_SHIFT_LINE_OR_1624_EVEN ()
                SPRITE_SHIFT_LINE_OR_1624_LEFT_RIGHT ()

                INC IXH
                LD E, IXH
                SPRITE_SHIFT_LINE_OR_1624_EVEN ()
                SPRITE_SHIFT_LINE_OR_1624_LEFT_RIGHT ()

                INC IXH
                LD E, IXH
                SPRITE_SHIFT_LINE_OR_1624_EVEN ()
                SPRITE_SHIFT_LINE_OR_1624_LEFT_RIGHT ()

                INC IXH
                LD E, IXH
                SPRITE_SHIFT_LINE_OR_1624_EVEN ()
                SPRITE_SHIFT_LINE_OR_1624_LEFT_RIGHT ()

                INC IXH
                LD E, IXH
                SPRITE_SHIFT_LINE_OR_1624_EVEN ()
                SPRITE_SHIFT_LINE_OR_1624_LEFT_RIGHT ()

                INC IXH
                LD E, IXH
                SPRITE_SHIFT_LINE_OR_1624_EVEN ()
                SPRITE_SHIFT_LINE_OR_1624_LEFT_RIGHT ()

                INC IXH
                LD E, IXH
                SPRITE_SHIFT_LINE_OR_1624_EVEN ()
                SPRITE_SHIFT_LINE_OR_1624_LEFT_RIGHT ()

                INC IXH
                LD E, IXH
                SPRITE_SHIFT_LINE_OR_1624_EVEN ()
                SPRITE_SHIFT_LINE_OR_1624_LEFT_RIGHT ()

STACK_EVEN_1    LD SP, $0000
                RET

ODD_1           LD  (STACK_ODD_1+1), SP     ; store sp
                LD  SP, HL              ;SP = SPRITE ADDRESS

                LD IXH, E               ;VPOS
                SPRITE_SHIFT_LINE_OR_1624_ODD ()
                SPRITE_SHIFT_LINE_OR_1624_LEFT ()

                DEC B

                INC IXH
                LD E, IXH
                SPRITE_SHIFT_LINE_OR_1624_EVEN ()
                SPRITE_SHIFT_LINE_OR_1624_RIGHT_LEFT ()

                INC IXH
                LD E, IXH
                SPRITE_SHIFT_LINE_OR_1624_EVEN ()
                SPRITE_SHIFT_LINE_OR_1624_RIGHT_LEFT ()

                INC IXH
                LD E, IXH
                SPRITE_SHIFT_LINE_OR_1624_EVEN ()
                SPRITE_SHIFT_LINE_OR_1624_RIGHT_LEFT ()

                INC IXH
                LD E, IXH
                SPRITE_SHIFT_LINE_OR_1624_EVEN ()
                SPRITE_SHIFT_LINE_OR_1624_RIGHT_LEFT ()

                INC IXH
                LD E, IXH
                SPRITE_SHIFT_LINE_OR_1624_EVEN ()
                SPRITE_SHIFT_LINE_OR_1624_RIGHT_LEFT ()

                INC IXH
                LD E, IXH
                SPRITE_SHIFT_LINE_OR_1624_EVEN ()
                SPRITE_SHIFT_LINE_OR_1624_RIGHT_LEFT ()

                INC IXH
                LD E, IXH
                SPRITE_SHIFT_LINE_OR_1624_EVEN ()
                SPRITE_SHIFT_LINE_OR_1624_RIGHT_LEFT ()

                INC IXH
                LD E, IXH
                SPRITE_SHIFT_LINE_OR_1624_EVEN ()
                SPRITE_SHIFT_LINE_OR_1624_LEFT ()

STACK_ODD_1     LD SP, $0000
                RET

        RET
       ENDP

CLR_LINE_1624_EVEN_ODD MACRO ()
 LD A, (BC)         ; HI BYTE POS                #7 7
 LD H, A            ;                            #4 11
 INC B              ;                            #4 15
 LD A, (BC)         ; SCREEN V TABLE LO          #7 22
 ADD A, E           ; LO BYTE POS + HOR BYTE POS #4 26
 LD L, A            ;                            #4 30
MEND

CLR_LONG_1624_EVEN_ODD MACRO ()
 LD     (HL), D ; PUT SCREEN BYTE
 INC    L       ; NEXT HOR
 LD     (HL), D ; PUT SCREEN BYTE
 INC    L       ; NEXT HOR
 LD     (HL), D ; PUT SCREEN BYTE
 INC    H       ; NEXT VER
 LD     (HL), D ; PUT SCREEN BYTE
 DEC    L       ; PREV HOR
 LD     (HL), D ; PUT SCREEN BYTE
 DEC    L       ; PREV HOR
 LD     (HL), D ; PUT SCREEN BYTE
MEND

CLR_WORD_1624_EVEN_ODD MACRO ()
 LD     (HL), D ; PUT SCREEN BYTE
 INC    L       ; NEXT HOR
 LD     (HL), D ; PUT SCREEN BYTE
 INC    L       ; NEXT HOR
 LD     (HL), D ; PUT SCREEN BYTE
MEND

CLEAR_1624      PROC
                LD  D, HIGH ScrBufY                 ; HOR BYTES
                LD  A, (DE)                         ; C=HOR BYTE POS
                LD  E,A

                LD  D,0

                SRL C
                JP  C, ODD

EVEN:           LD B, HIGH ScrBufEvenH
                CLR_LINE_1624_EVEN_ODD () ; 0
                DEC B
                CLR_LONG_1624_EVEN_ODD ()
                INC C

                CLR_LINE_1624_EVEN_ODD () ; 2
                DEC B
                CLR_LONG_1624_EVEN_ODD ()
                INC C

                CLR_LINE_1624_EVEN_ODD () ; 4
                DEC B
                CLR_LONG_1624_EVEN_ODD ()
                INC C

                CLR_LINE_1624_EVEN_ODD () ; 6
                DEC B
                CLR_LONG_1624_EVEN_ODD ()
                INC C

                CLR_LINE_1624_EVEN_ODD () ; 8
                DEC B
                CLR_LONG_1624_EVEN_ODD ()
                INC C

                CLR_LINE_1624_EVEN_ODD () ; 10
                DEC B
                CLR_LONG_1624_EVEN_ODD ()
                INC C

                CLR_LINE_1624_EVEN_ODD () ; 12
                DEC B
                CLR_LONG_1624_EVEN_ODD ()
                INC C

                CLR_LINE_1624_EVEN_ODD () ; 14
                CLR_LONG_1624_EVEN_ODD ()
                RET

ODD:            LD B, HIGH ScrBufOddH
                CLR_LINE_1624_EVEN_ODD () ; 0
                CLR_WORD_1624_EVEN_ODD ()
                INC C

                LD B, HIGH ScrBufEvenH
                CLR_LINE_1624_EVEN_ODD () ; 1
                DEC B
                CLR_LONG_1624_EVEN_ODD ()
                INC C

                CLR_LINE_1624_EVEN_ODD () ; 3
                DEC B
                CLR_LONG_1624_EVEN_ODD ()
                INC C

                CLR_LINE_1624_EVEN_ODD () ; 5
                DEC B
                CLR_LONG_1624_EVEN_ODD ()
                INC C

                CLR_LINE_1624_EVEN_ODD () ; 7
                DEC B
                CLR_LONG_1624_EVEN_ODD ()
                INC C

                CLR_LINE_1624_EVEN_ODD () ; 9
                DEC B
                CLR_LONG_1624_EVEN_ODD ()
                INC C

                CLR_LINE_1624_EVEN_ODD () ; 11
                DEC B
                CLR_LONG_1624_EVEN_ODD ()
                INC C

                CLR_LINE_1624_EVEN_ODD () ; 13
                DEC B
                CLR_LONG_1624_EVEN_ODD ()
                INC C

                CLR_LINE_1624_EVEN_ODD () ; 15
                CLR_WORD_1624_EVEN_ODD ()
                RET
                ENDP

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
OR_TAB
 DEFB OR_TAB_01_LO/256,OR_TAB_02_LO/256,OR_TAB_04_LO/256,OR_TAB_08_LO/256,OR_TAB_10_LO/256,OR_TAB_20_LO/256,OR_TAB_40_LO/256,OR_TAB_80_LO/256
 DEFB OR_TAB_01_LO/256,OR_TAB_02_LO/256,OR_TAB_04_LO/256,OR_TAB_08_LO/256,OR_TAB_10_LO/256,OR_TAB_20_LO/256,OR_TAB_40_LO/256,OR_TAB_80_LO/256
 DEFB OR_TAB_01_LO/256,OR_TAB_02_LO/256,OR_TAB_04_LO/256,OR_TAB_08_LO/256,OR_TAB_10_LO/256,OR_TAB_20_LO/256,OR_TAB_40_LO/256,OR_TAB_80_LO/256
 DEFB OR_TAB_01_LO/256,OR_TAB_02_LO/256,OR_TAB_04_LO/256,OR_TAB_08_LO/256,OR_TAB_10_LO/256,OR_TAB_20_LO/256,OR_TAB_40_LO/256,OR_TAB_80_LO/256
 DEFB OR_TAB_01_LO/256,OR_TAB_02_LO/256,OR_TAB_04_LO/256,OR_TAB_08_LO/256,OR_TAB_10_LO/256,OR_TAB_20_LO/256,OR_TAB_40_LO/256,OR_TAB_80_LO/256
 DEFB OR_TAB_01_LO/256,OR_TAB_02_LO/256,OR_TAB_04_LO/256,OR_TAB_08_LO/256,OR_TAB_10_LO/256,OR_TAB_20_LO/256,OR_TAB_40_LO/256,OR_TAB_80_LO/256
 DEFB OR_TAB_01_LO/256,OR_TAB_02_LO/256,OR_TAB_04_LO/256,OR_TAB_08_LO/256,OR_TAB_10_LO/256,OR_TAB_20_LO/256,OR_TAB_40_LO/256,OR_TAB_80_LO/256
 DEFB OR_TAB_01_LO/256,OR_TAB_02_LO/256,OR_TAB_04_LO/256,OR_TAB_08_LO/256,OR_TAB_10_LO/256,OR_TAB_20_LO/256,OR_TAB_40_LO/256,OR_TAB_80_LO/256
 DEFB OR_TAB_01_LO/256,OR_TAB_02_LO/256,OR_TAB_04_LO/256,OR_TAB_08_LO/256,OR_TAB_10_LO/256,OR_TAB_20_LO/256,OR_TAB_40_LO/256,OR_TAB_80_LO/256
 DEFB OR_TAB_01_LO/256,OR_TAB_02_LO/256,OR_TAB_04_LO/256,OR_TAB_08_LO/256,OR_TAB_10_LO/256,OR_TAB_20_LO/256,OR_TAB_40_LO/256,OR_TAB_80_LO/256
 DEFB OR_TAB_01_LO/256,OR_TAB_02_LO/256,OR_TAB_04_LO/256,OR_TAB_08_LO/256,OR_TAB_10_LO/256,OR_TAB_20_LO/256,OR_TAB_40_LO/256,OR_TAB_80_LO/256
 DEFB OR_TAB_01_LO/256,OR_TAB_02_LO/256,OR_TAB_04_LO/256,OR_TAB_08_LO/256,OR_TAB_10_LO/256,OR_TAB_20_LO/256,OR_TAB_40_LO/256,OR_TAB_80_LO/256
 DEFB OR_TAB_01_LO/256,OR_TAB_02_LO/256,OR_TAB_04_LO/256,OR_TAB_08_LO/256,OR_TAB_10_LO/256,OR_TAB_20_LO/256,OR_TAB_40_LO/256,OR_TAB_80_LO/256
 DEFB OR_TAB_01_LO/256,OR_TAB_02_LO/256,OR_TAB_04_LO/256,OR_TAB_08_LO/256,OR_TAB_10_LO/256,OR_TAB_20_LO/256,OR_TAB_40_LO/256,OR_TAB_80_LO/256
 DEFB OR_TAB_01_LO/256,OR_TAB_02_LO/256,OR_TAB_04_LO/256,OR_TAB_08_LO/256,OR_TAB_10_LO/256,OR_TAB_20_LO/256,OR_TAB_40_LO/256,OR_TAB_80_LO/256
 DEFB OR_TAB_01_LO/256,OR_TAB_02_LO/256,OR_TAB_04_LO/256,OR_TAB_08_LO/256,OR_TAB_10_LO/256,OR_TAB_20_LO/256,OR_TAB_40_LO/256,OR_TAB_80_LO/256
 DEFB OR_TAB_01_LO/256,OR_TAB_02_LO/256,OR_TAB_04_LO/256,OR_TAB_08_LO/256,OR_TAB_10_LO/256,OR_TAB_20_LO/256,OR_TAB_40_LO/256,OR_TAB_80_LO/256
 DEFB OR_TAB_01_LO/256,OR_TAB_02_LO/256,OR_TAB_04_LO/256,OR_TAB_08_LO/256,OR_TAB_10_LO/256,OR_TAB_20_LO/256,OR_TAB_40_LO/256,OR_TAB_80_LO/256
 DEFB OR_TAB_01_LO/256,OR_TAB_02_LO/256,OR_TAB_04_LO/256,OR_TAB_08_LO/256,OR_TAB_10_LO/256,OR_TAB_20_LO/256,OR_TAB_40_LO/256,OR_TAB_80_LO/256
 DEFB OR_TAB_01_LO/256,OR_TAB_02_LO/256,OR_TAB_04_LO/256,OR_TAB_08_LO/256,OR_TAB_10_LO/256,OR_TAB_20_LO/256,OR_TAB_40_LO/256,OR_TAB_80_LO/256
 DEFB OR_TAB_01_LO/256,OR_TAB_02_LO/256,OR_TAB_04_LO/256,OR_TAB_08_LO/256,OR_TAB_10_LO/256,OR_TAB_20_LO/256,OR_TAB_40_LO/256,OR_TAB_80_LO/256
 DEFB OR_TAB_01_LO/256,OR_TAB_02_LO/256,OR_TAB_04_LO/256,OR_TAB_08_LO/256,OR_TAB_10_LO/256,OR_TAB_20_LO/256,OR_TAB_40_LO/256,OR_TAB_80_LO/256
 DEFB OR_TAB_01_LO/256,OR_TAB_02_LO/256,OR_TAB_04_LO/256,OR_TAB_08_LO/256,OR_TAB_10_LO/256,OR_TAB_20_LO/256,OR_TAB_40_LO/256,OR_TAB_80_LO/256
 DEFB OR_TAB_01_LO/256,OR_TAB_02_LO/256,OR_TAB_04_LO/256,OR_TAB_08_LO/256,OR_TAB_10_LO/256,OR_TAB_20_LO/256,OR_TAB_40_LO/256,OR_TAB_80_LO/256
 DEFB OR_TAB_01_LO/256,OR_TAB_02_LO/256,OR_TAB_04_LO/256,OR_TAB_08_LO/256,OR_TAB_10_LO/256,OR_TAB_20_LO/256,OR_TAB_40_LO/256,OR_TAB_80_LO/256
 DEFB OR_TAB_01_LO/256,OR_TAB_02_LO/256,OR_TAB_04_LO/256,OR_TAB_08_LO/256,OR_TAB_10_LO/256,OR_TAB_20_LO/256,OR_TAB_40_LO/256,OR_TAB_80_LO/256
 DEFB OR_TAB_01_LO/256,OR_TAB_02_LO/256,OR_TAB_04_LO/256,OR_TAB_08_LO/256,OR_TAB_10_LO/256,OR_TAB_20_LO/256,OR_TAB_40_LO/256,OR_TAB_80_LO/256
 DEFB OR_TAB_01_LO/256,OR_TAB_02_LO/256,OR_TAB_04_LO/256,OR_TAB_08_LO/256,OR_TAB_10_LO/256,OR_TAB_20_LO/256,OR_TAB_40_LO/256,OR_TAB_80_LO/256
 DEFB OR_TAB_01_LO/256,OR_TAB_02_LO/256,OR_TAB_04_LO/256,OR_TAB_08_LO/256,OR_TAB_10_LO/256,OR_TAB_20_LO/256,OR_TAB_40_LO/256,OR_TAB_80_LO/256
 DEFB OR_TAB_01_LO/256,OR_TAB_02_LO/256,OR_TAB_04_LO/256,OR_TAB_08_LO/256,OR_TAB_10_LO/256,OR_TAB_20_LO/256,OR_TAB_40_LO/256,OR_TAB_80_LO/256
 DEFB OR_TAB_01_LO/256,OR_TAB_02_LO/256,OR_TAB_04_LO/256,OR_TAB_08_LO/256,OR_TAB_10_LO/256,OR_TAB_20_LO/256,OR_TAB_40_LO/256,OR_TAB_80_LO/256
 DEFB OR_TAB_01_LO/256,OR_TAB_02_LO/256,OR_TAB_04_LO/256,OR_TAB_08_LO/256,OR_TAB_10_LO/256,OR_TAB_20_LO/256,OR_TAB_40_LO/256,OR_TAB_80_LO/256

ALIGN $100
OR_TAB_01_LO
 DEFB $00,$80,$40,$C0,$20,$A0,$60,$E0,$10,$90,$50,$D0,$30,$B0,$70,$F0,$08,$88,$48,$C8,$28,$A8,$68,$E8,$18,$98,$58,$D8,$38,$B8,$78,$F8,$04,$84,$44,$C4,$24,$A4,$64,$E4,$14,$94,$54,$D4,$34,$B4,$74,$F4,$0C,$8C,$4C,$CC,$2C,$AC,$6C,$EC,$1C,$9C,$5C,$DC,$3C,$BC,$7C,$FC
 DEFB $02,$82,$42,$C2,$22,$A2,$62,$E2,$12,$92,$52,$D2,$32,$B2,$72,$F2,$0A,$8A,$4A,$CA,$2A,$AA,$6A,$EA,$1A,$9A,$5A,$DA,$3A,$BA,$7A,$FA,$06,$86,$46,$C6,$26,$A6,$66,$E6,$16,$96,$56,$D6,$36,$B6,$76,$F6,$0E,$8E,$4E,$CE,$2E,$AE,$6E,$EE,$1E,$9E,$5E,$DE,$3E,$BE,$7E,$FE
 DEFB $01,$81,$41,$C1,$21,$A1,$61,$E1,$11,$91,$51,$D1,$31,$B1,$71,$F1,$09,$89,$49,$C9,$29,$A9,$69,$E9,$19,$99,$59,$D9,$39,$B9,$79,$F9,$05,$85,$45,$C5,$25,$A5,$65,$E5,$15,$95,$55,$D5,$35,$B5,$75,$F5,$0D,$8D,$4D,$CD,$2D,$AD,$6D,$ED,$1D,$9D,$5D,$DD,$3D,$BD,$7D,$FD
 DEFB $03,$83,$43,$C3,$23,$A3,$63,$E3,$13,$93,$53,$D3,$33,$B3,$73,$F3,$0B,$8B,$4B,$CB,$2B,$AB,$6B,$EB,$1B,$9B,$5B,$DB,$3B,$BB,$7B,$FB,$07,$87,$47,$C7,$27,$A7,$67,$E7,$17,$97,$57,$D7,$37,$B7,$77,$F7,$0F,$8F,$4F,$CF,$2F,$AF,$6F,$EF,$1F,$9F,$5F,$DF,$3F,$BF,$7F,$FF
OR_TAB_01_HI
 DEFB $00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00
 DEFB $00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00
 DEFB $00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00
 DEFB $00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00
OR_TAB_02_LO
 DEFB $00,$40,$20,$60,$10,$50,$30,$70,$08,$48,$28,$68,$18,$58,$38,$78,$04,$44,$24,$64,$14,$54,$34,$74,$0C,$4C,$2C,$6C,$1C,$5C,$3C,$7C,$02,$42,$22,$62,$12,$52,$32,$72,$0A,$4A,$2A,$6A,$1A,$5A,$3A,$7A,$06,$46,$26,$66,$16,$56,$36,$76,$0E,$4E,$2E,$6E,$1E,$5E,$3E,$7E
 DEFB $01,$41,$21,$61,$11,$51,$31,$71,$09,$49,$29,$69,$19,$59,$39,$79,$05,$45,$25,$65,$15,$55,$35,$75,$0D,$4D,$2D,$6D,$1D,$5D,$3D,$7D,$03,$43,$23,$63,$13,$53,$33,$73,$0B,$4B,$2B,$6B,$1B,$5B,$3B,$7B,$07,$47,$27,$67,$17,$57,$37,$77,$0F,$4F,$2F,$6F,$1F,$5F,$3F,$7F
 DEFB $00,$40,$20,$60,$10,$50,$30,$70,$08,$48,$28,$68,$18,$58,$38,$78,$04,$44,$24,$64,$14,$54,$34,$74,$0C,$4C,$2C,$6C,$1C,$5C,$3C,$7C,$02,$42,$22,$62,$12,$52,$32,$72,$0A,$4A,$2A,$6A,$1A,$5A,$3A,$7A,$06,$46,$26,$66,$16,$56,$36,$76,$0E,$4E,$2E,$6E,$1E,$5E,$3E,$7E
 DEFB $01,$41,$21,$61,$11,$51,$31,$71,$09,$49,$29,$69,$19,$59,$39,$79,$05,$45,$25,$65,$15,$55,$35,$75,$0D,$4D,$2D,$6D,$1D,$5D,$3D,$7D,$03,$43,$23,$63,$13,$53,$33,$73,$0B,$4B,$2B,$6B,$1B,$5B,$3B,$7B,$07,$47,$27,$67,$17,$57,$37,$77,$0F,$4F,$2F,$6F,$1F,$5F,$3F,$7F
OR_TAB_02_HI
 DEFB $00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00
 DEFB $00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00
 DEFB $80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80
 DEFB $80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80
OR_TAB_04_LO
 DEFB $00,$20,$10,$30,$08,$28,$18,$38,$04,$24,$14,$34,$0C,$2C,$1C,$3C,$02,$22,$12,$32,$0A,$2A,$1A,$3A,$06,$26,$16,$36,$0E,$2E,$1E,$3E,$01,$21,$11,$31,$09,$29,$19,$39,$05,$25,$15,$35,$0D,$2D,$1D,$3D,$03,$23,$13,$33,$0B,$2B,$1B,$3B,$07,$27,$17,$37,$0F,$2F,$1F,$3F
 DEFB $00,$20,$10,$30,$08,$28,$18,$38,$04,$24,$14,$34,$0C,$2C,$1C,$3C,$02,$22,$12,$32,$0A,$2A,$1A,$3A,$06,$26,$16,$36,$0E,$2E,$1E,$3E,$01,$21,$11,$31,$09,$29,$19,$39,$05,$25,$15,$35,$0D,$2D,$1D,$3D,$03,$23,$13,$33,$0B,$2B,$1B,$3B,$07,$27,$17,$37,$0F,$2F,$1F,$3F
 DEFB $00,$20,$10,$30,$08,$28,$18,$38,$04,$24,$14,$34,$0C,$2C,$1C,$3C,$02,$22,$12,$32,$0A,$2A,$1A,$3A,$06,$26,$16,$36,$0E,$2E,$1E,$3E,$01,$21,$11,$31,$09,$29,$19,$39,$05,$25,$15,$35,$0D,$2D,$1D,$3D,$03,$23,$13,$33,$0B,$2B,$1B,$3B,$07,$27,$17,$37,$0F,$2F,$1F,$3F
 DEFB $00,$20,$10,$30,$08,$28,$18,$38,$04,$24,$14,$34,$0C,$2C,$1C,$3C,$02,$22,$12,$32,$0A,$2A,$1A,$3A,$06,$26,$16,$36,$0E,$2E,$1E,$3E,$01,$21,$11,$31,$09,$29,$19,$39,$05,$25,$15,$35,$0D,$2D,$1D,$3D,$03,$23,$13,$33,$0B,$2B,$1B,$3B,$07,$27,$17,$37,$0F,$2F,$1F,$3F
OR_TAB_04_HI
 DEFB $00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00
 DEFB $80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80
 DEFB $40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40
 DEFB $C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0
OR_TAB_08_LO
 DEFB $00,$10,$08,$18,$04,$14,$0C,$1C,$02,$12,$0A,$1A,$06,$16,$0E,$1E,$01,$11,$09,$19,$05,$15,$0D,$1D,$03,$13,$0B,$1B,$07,$17,$0F,$1F,$00,$10,$08,$18,$04,$14,$0C,$1C,$02,$12,$0A,$1A,$06,$16,$0E,$1E,$01,$11,$09,$19,$05,$15,$0D,$1D,$03,$13,$0B,$1B,$07,$17,$0F,$1F
 DEFB $00,$10,$08,$18,$04,$14,$0C,$1C,$02,$12,$0A,$1A,$06,$16,$0E,$1E,$01,$11,$09,$19,$05,$15,$0D,$1D,$03,$13,$0B,$1B,$07,$17,$0F,$1F,$00,$10,$08,$18,$04,$14,$0C,$1C,$02,$12,$0A,$1A,$06,$16,$0E,$1E,$01,$11,$09,$19,$05,$15,$0D,$1D,$03,$13,$0B,$1B,$07,$17,$0F,$1F
 DEFB $00,$10,$08,$18,$04,$14,$0C,$1C,$02,$12,$0A,$1A,$06,$16,$0E,$1E,$01,$11,$09,$19,$05,$15,$0D,$1D,$03,$13,$0B,$1B,$07,$17,$0F,$1F,$00,$10,$08,$18,$04,$14,$0C,$1C,$02,$12,$0A,$1A,$06,$16,$0E,$1E,$01,$11,$09,$19,$05,$15,$0D,$1D,$03,$13,$0B,$1B,$07,$17,$0F,$1F
 DEFB $00,$10,$08,$18,$04,$14,$0C,$1C,$02,$12,$0A,$1A,$06,$16,$0E,$1E,$01,$11,$09,$19,$05,$15,$0D,$1D,$03,$13,$0B,$1B,$07,$17,$0F,$1F,$00,$10,$08,$18,$04,$14,$0C,$1C,$02,$12,$0A,$1A,$06,$16,$0E,$1E,$01,$11,$09,$19,$05,$15,$0D,$1D,$03,$13,$0B,$1B,$07,$17,$0F,$1F
OR_TAB_08_HI
 DEFB $00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80
 DEFB $40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0
 DEFB $20,$20,$20,$20,$20,$20,$20,$20,$20,$20,$20,$20,$20,$20,$20,$20,$20,$20,$20,$20,$20,$20,$20,$20,$20,$20,$20,$20,$20,$20,$20,$20,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0
 DEFB $60,$60,$60,$60,$60,$60,$60,$60,$60,$60,$60,$60,$60,$60,$60,$60,$60,$60,$60,$60,$60,$60,$60,$60,$60,$60,$60,$60,$60,$60,$60,$60,$E0,$E0,$E0,$E0,$E0,$E0,$E0,$E0,$E0,$E0,$E0,$E0,$E0,$E0,$E0,$E0,$E0,$E0,$E0,$E0,$E0,$E0,$E0,$E0,$E0,$E0,$E0,$E0,$E0,$E0,$E0,$E0
OR_TAB_10_LO
 DEFB $00,$08,$04,$0C,$02,$0A,$06,$0E,$01,$09,$05,$0D,$03,$0B,$07,$0F,$00,$08,$04,$0C,$02,$0A,$06,$0E,$01,$09,$05,$0D,$03,$0B,$07,$0F,$00,$08,$04,$0C,$02,$0A,$06,$0E,$01,$09,$05,$0D,$03,$0B,$07,$0F,$00,$08,$04,$0C,$02,$0A,$06,$0E,$01,$09,$05,$0D,$03,$0B,$07,$0F
 DEFB $00,$08,$04,$0C,$02,$0A,$06,$0E,$01,$09,$05,$0D,$03,$0B,$07,$0F,$00,$08,$04,$0C,$02,$0A,$06,$0E,$01,$09,$05,$0D,$03,$0B,$07,$0F,$00,$08,$04,$0C,$02,$0A,$06,$0E,$01,$09,$05,$0D,$03,$0B,$07,$0F,$00,$08,$04,$0C,$02,$0A,$06,$0E,$01,$09,$05,$0D,$03,$0B,$07,$0F
 DEFB $00,$08,$04,$0C,$02,$0A,$06,$0E,$01,$09,$05,$0D,$03,$0B,$07,$0F,$00,$08,$04,$0C,$02,$0A,$06,$0E,$01,$09,$05,$0D,$03,$0B,$07,$0F,$00,$08,$04,$0C,$02,$0A,$06,$0E,$01,$09,$05,$0D,$03,$0B,$07,$0F,$00,$08,$04,$0C,$02,$0A,$06,$0E,$01,$09,$05,$0D,$03,$0B,$07,$0F
 DEFB $00,$08,$04,$0C,$02,$0A,$06,$0E,$01,$09,$05,$0D,$03,$0B,$07,$0F,$00,$08,$04,$0C,$02,$0A,$06,$0E,$01,$09,$05,$0D,$03,$0B,$07,$0F,$00,$08,$04,$0C,$02,$0A,$06,$0E,$01,$09,$05,$0D,$03,$0B,$07,$0F,$00,$08,$04,$0C,$02,$0A,$06,$0E,$01,$09,$05,$0D,$03,$0B,$07,$0F
OR_TAB_10_HI
 DEFB $00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$80,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$40,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0
 DEFB $20,$20,$20,$20,$20,$20,$20,$20,$20,$20,$20,$20,$20,$20,$20,$20,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$60,$60,$60,$60,$60,$60,$60,$60,$60,$60,$60,$60,$60,$60,$60,$60,$E0,$E0,$E0,$E0,$E0,$E0,$E0,$E0,$E0,$E0,$E0,$E0,$E0,$E0,$E0,$E0
 DEFB $10,$10,$10,$10,$10,$10,$10,$10,$10,$10,$10,$10,$10,$10,$10,$10,$90,$90,$90,$90,$90,$90,$90,$90,$90,$90,$90,$90,$90,$90,$90,$90,$50,$50,$50,$50,$50,$50,$50,$50,$50,$50,$50,$50,$50,$50,$50,$50,$D0,$D0,$D0,$D0,$D0,$D0,$D0,$D0,$D0,$D0,$D0,$D0,$D0,$D0,$D0,$D0
 DEFB $30,$30,$30,$30,$30,$30,$30,$30,$30,$30,$30,$30,$30,$30,$30,$30,$B0,$B0,$B0,$B0,$B0,$B0,$B0,$B0,$B0,$B0,$B0,$B0,$B0,$B0,$B0,$B0,$70,$70,$70,$70,$70,$70,$70,$70,$70,$70,$70,$70,$70,$70,$70,$70,$F0,$F0,$F0,$F0,$F0,$F0,$F0,$F0,$F0,$F0,$F0,$F0,$F0,$F0,$F0,$F0
OR_TAB_20_LO
 DEFB $00,$04,$02,$06,$01,$05,$03,$07,$00,$04,$02,$06,$01,$05,$03,$07,$00,$04,$02,$06,$01,$05,$03,$07,$00,$04,$02,$06,$01,$05,$03,$07,$00,$04,$02,$06,$01,$05,$03,$07,$00,$04,$02,$06,$01,$05,$03,$07,$00,$04,$02,$06,$01,$05,$03,$07,$00,$04,$02,$06,$01,$05,$03,$07
 DEFB $00,$04,$02,$06,$01,$05,$03,$07,$00,$04,$02,$06,$01,$05,$03,$07,$00,$04,$02,$06,$01,$05,$03,$07,$00,$04,$02,$06,$01,$05,$03,$07,$00,$04,$02,$06,$01,$05,$03,$07,$00,$04,$02,$06,$01,$05,$03,$07,$00,$04,$02,$06,$01,$05,$03,$07,$00,$04,$02,$06,$01,$05,$03,$07
 DEFB $00,$04,$02,$06,$01,$05,$03,$07,$00,$04,$02,$06,$01,$05,$03,$07,$00,$04,$02,$06,$01,$05,$03,$07,$00,$04,$02,$06,$01,$05,$03,$07,$00,$04,$02,$06,$01,$05,$03,$07,$00,$04,$02,$06,$01,$05,$03,$07,$00,$04,$02,$06,$01,$05,$03,$07,$00,$04,$02,$06,$01,$05,$03,$07
 DEFB $00,$04,$02,$06,$01,$05,$03,$07,$00,$04,$02,$06,$01,$05,$03,$07,$00,$04,$02,$06,$01,$05,$03,$07,$00,$04,$02,$06,$01,$05,$03,$07,$00,$04,$02,$06,$01,$05,$03,$07,$00,$04,$02,$06,$01,$05,$03,$07,$00,$04,$02,$06,$01,$05,$03,$07,$00,$04,$02,$06,$01,$05,$03,$07
OR_TAB_20_HI
 DEFB $00,$00,$00,$00,$00,$00,$00,$00,$80,$80,$80,$80,$80,$80,$80,$80,$40,$40,$40,$40,$40,$40,$40,$40,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$C0,$20,$20,$20,$20,$20,$20,$20,$20,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$A0,$60,$60,$60,$60,$60,$60,$60,$60,$E0,$E0,$E0,$E0,$E0,$E0,$E0,$E0
 DEFB $10,$10,$10,$10,$10,$10,$10,$10,$90,$90,$90,$90,$90,$90,$90,$90,$50,$50,$50,$50,$50,$50,$50,$50,$D0,$D0,$D0,$D0,$D0,$D0,$D0,$D0,$30,$30,$30,$30,$30,$30,$30,$30,$B0,$B0,$B0,$B0,$B0,$B0,$B0,$B0,$70,$70,$70,$70,$70,$70,$70,$70,$F0,$F0,$F0,$F0,$F0,$F0,$F0,$F0
 DEFB $08,$08,$08,$08,$08,$08,$08,$08,$88,$88,$88,$88,$88,$88,$88,$88,$48,$48,$48,$48,$48,$48,$48,$48,$C8,$C8,$C8,$C8,$C8,$C8,$C8,$C8,$28,$28,$28,$28,$28,$28,$28,$28,$A8,$A8,$A8,$A8,$A8,$A8,$A8,$A8,$68,$68,$68,$68,$68,$68,$68,$68,$E8,$E8,$E8,$E8,$E8,$E8,$E8,$E8
 DEFB $18,$18,$18,$18,$18,$18,$18,$18,$98,$98,$98,$98,$98,$98,$98,$98,$58,$58,$58,$58,$58,$58,$58,$58,$D8,$D8,$D8,$D8,$D8,$D8,$D8,$D8,$38,$38,$38,$38,$38,$38,$38,$38,$B8,$B8,$B8,$B8,$B8,$B8,$B8,$B8,$78,$78,$78,$78,$78,$78,$78,$78,$F8,$F8,$F8,$F8,$F8,$F8,$F8,$F8
OR_TAB_40_LO
 DEFB $00,$02,$01,$03,$00,$02,$01,$03,$00,$02,$01,$03,$00,$02,$01,$03,$00,$02,$01,$03,$00,$02,$01,$03,$00,$02,$01,$03,$00,$02,$01,$03,$00,$02,$01,$03,$00,$02,$01,$03,$00,$02,$01,$03,$00,$02,$01,$03,$00,$02,$01,$03,$00,$02,$01,$03,$00,$02,$01,$03,$00,$02,$01,$03
 DEFB $00,$02,$01,$03,$00,$02,$01,$03,$00,$02,$01,$03,$00,$02,$01,$03,$00,$02,$01,$03,$00,$02,$01,$03,$00,$02,$01,$03,$00,$02,$01,$03,$00,$02,$01,$03,$00,$02,$01,$03,$00,$02,$01,$03,$00,$02,$01,$03,$00,$02,$01,$03,$00,$02,$01,$03,$00,$02,$01,$03,$00,$02,$01,$03
 DEFB $00,$02,$01,$03,$00,$02,$01,$03,$00,$02,$01,$03,$00,$02,$01,$03,$00,$02,$01,$03,$00,$02,$01,$03,$00,$02,$01,$03,$00,$02,$01,$03,$00,$02,$01,$03,$00,$02,$01,$03,$00,$02,$01,$03,$00,$02,$01,$03,$00,$02,$01,$03,$00,$02,$01,$03,$00,$02,$01,$03,$00,$02,$01,$03
 DEFB $00,$02,$01,$03,$00,$02,$01,$03,$00,$02,$01,$03,$00,$02,$01,$03,$00,$02,$01,$03,$00,$02,$01,$03,$00,$02,$01,$03,$00,$02,$01,$03,$00,$02,$01,$03,$00,$02,$01,$03,$00,$02,$01,$03,$00,$02,$01,$03,$00,$02,$01,$03,$00,$02,$01,$03,$00,$02,$01,$03,$00,$02,$01,$03
OR_TAB_40_HI
 DEFB $00,$00,$00,$00,$80,$80,$80,$80,$40,$40,$40,$40,$C0,$C0,$C0,$C0,$20,$20,$20,$20,$A0,$A0,$A0,$A0,$60,$60,$60,$60,$E0,$E0,$E0,$E0,$10,$10,$10,$10,$90,$90,$90,$90,$50,$50,$50,$50,$D0,$D0,$D0,$D0,$30,$30,$30,$30,$B0,$B0,$B0,$B0,$70,$70,$70,$70,$F0,$F0,$F0,$F0
 DEFB $08,$08,$08,$08,$88,$88,$88,$88,$48,$48,$48,$48,$C8,$C8,$C8,$C8,$28,$28,$28,$28,$A8,$A8,$A8,$A8,$68,$68,$68,$68,$E8,$E8,$E8,$E8,$18,$18,$18,$18,$98,$98,$98,$98,$58,$58,$58,$58,$D8,$D8,$D8,$D8,$38,$38,$38,$38,$B8,$B8,$B8,$B8,$78,$78,$78,$78,$F8,$F8,$F8,$F8
 DEFB $04,$04,$04,$04,$84,$84,$84,$84,$44,$44,$44,$44,$C4,$C4,$C4,$C4,$24,$24,$24,$24,$A4,$A4,$A4,$A4,$64,$64,$64,$64,$E4,$E4,$E4,$E4,$14,$14,$14,$14,$94,$94,$94,$94,$54,$54,$54,$54,$D4,$D4,$D4,$D4,$34,$34,$34,$34,$B4,$B4,$B4,$B4,$74,$74,$74,$74,$F4,$F4,$F4,$F4
 DEFB $0C,$0C,$0C,$0C,$8C,$8C,$8C,$8C,$4C,$4C,$4C,$4C,$CC,$CC,$CC,$CC,$2C,$2C,$2C,$2C,$AC,$AC,$AC,$AC,$6C,$6C,$6C,$6C,$EC,$EC,$EC,$EC,$1C,$1C,$1C,$1C,$9C,$9C,$9C,$9C,$5C,$5C,$5C,$5C,$DC,$DC,$DC,$DC,$3C,$3C,$3C,$3C,$BC,$BC,$BC,$BC,$7C,$7C,$7C,$7C,$FC,$FC,$FC,$FC
OR_TAB_80_LO
 DEFB $00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01
 DEFB $00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01
 DEFB $00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01
 DEFB $00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01,$00,$01
OR_TAB_80_HI
 DEFB $00,$00,$80,$80,$40,$40,$C0,$C0,$20,$20,$A0,$A0,$60,$60,$E0,$E0,$10,$10,$90,$90,$50,$50,$D0,$D0,$30,$30,$B0,$B0,$70,$70,$F0,$F0,$08,$08,$88,$88,$48,$48,$C8,$C8,$28,$28,$A8,$A8,$68,$68,$E8,$E8,$18,$18,$98,$98,$58,$58,$D8,$D8,$38,$38,$B8,$B8,$78,$78,$F8,$F8
 DEFB $04,$04,$84,$84,$44,$44,$C4,$C4,$24,$24,$A4,$A4,$64,$64,$E4,$E4,$14,$14,$94,$94,$54,$54,$D4,$D4,$34,$34,$B4,$B4,$74,$74,$F4,$F4,$0C,$0C,$8C,$8C,$4C,$4C,$CC,$CC,$2C,$2C,$AC,$AC,$6C,$6C,$EC,$EC,$1C,$1C,$9C,$9C,$5C,$5C,$DC,$DC,$3C,$3C,$BC,$BC,$7C,$7C,$FC,$FC
 DEFB $02,$02,$82,$82,$42,$42,$C2,$C2,$22,$22,$A2,$A2,$62,$62,$E2,$E2,$12,$12,$92,$92,$52,$52,$D2,$D2,$32,$32,$B2,$B2,$72,$72,$F2,$F2,$0A,$0A,$8A,$8A,$4A,$4A,$CA,$CA,$2A,$2A,$AA,$AA,$6A,$6A,$EA,$EA,$1A,$1A,$9A,$9A,$5A,$5A,$DA,$DA,$3A,$3A,$BA,$BA,$7A,$7A,$FA,$FA
 DEFB $06,$06,$86,$86,$46,$46,$C6,$C6,$26,$26,$A6,$A6,$66,$66,$E6,$E6,$16,$16,$96,$96,$56,$56,$D6,$D6,$36,$36,$B6,$B6,$76,$76,$F6,$F6,$0E,$0E,$8E,$8E,$4E,$4E,$CE,$CE,$2E,$2E,$AE,$AE,$6E,$6E,$EE,$EE,$1E,$1E,$9E,$9E,$5E,$5E,$DE,$DE,$3E,$3E,$BE,$BE,$7E,$7E,$FE,$FE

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

ends:           dw 0

