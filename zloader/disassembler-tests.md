# Disassembler Test Cases

This file contains a bunch of test cases to exercise all the
paths through the disassembler. The tests are manual. Running
the system from a serial port, enter the command:

`m 0`

then paste in the hex block at the start of a section. Then
use `di 0` to invoke the disassembler and manually compare
to the opcode descriptions listed below.


NO PREFIX TEST CASES
========================
00 08 76 D9 E3 EB F3 F9 FB 10 FE 18 04 20 FC 38
02 01 34 12 31 00 80 09 29 02 1A 22 78 56 2A BC
9A 32 F0 DE 3A 21 43 03 1B 04 34 0D 3D 06 55 36
AA 07 1F 27 2F 37 3F 41 66 77 7F 80 8E 97 98 A1
AA B3 BE C0 F8 C9 E9 C1 F5 C2 34 12 FA 78 56 C3
BC 9A D3 64 DB 81 C4 10 00 FC 20 00 CD 30 00 C6
01 FE 0D C7 FF

TEST_NOPREF:
  ; --- _desc_1 exceptions ---
  DB      $00                     ; 1B: NOP
  DB      $08                     ; 1B: EX AF,AF'
  DB      $76                     ; 1B: HALT
  DB      $D9                     ; 1B: EXX
  DB      $E3                     ; 1B: EX (SP),HL
  DB      $EB                     ; 1B: EX DE,HL
  DB      $F3                     ; 1B: DI
  DB      $F9                     ; 1B: LD SP,HL
  DB      $FB                     ; 1B: EI

  ; --- x = 0, z = 0: DJNZ / JR / JR cc ---
  DB      $10, $FE                ; 2B: DJNZ FEh (CT_REL)
  DB      $18, $04                ; 2B: JR 04h   (CT_REL)
  DB      $20, $FC                ; 2B: JR NZ,FCh (CT_REL)
  DB      $38, $02                ; 2B: JR C,02h  (CT_REL)

  ; --- x = 0, z = 1: LD rp,nn & ADD HL,rp ---
  DB      $01, $34, $12           ; 3B: LD BC,1234h     ***
  DB      $31, $00, $80           ; 3B: LD SP,8000h     ***
  DB      $09                     ; 1B: ADD HL,BC
  DB      $29                     ; 1B: ADD HL,HL

  ; --- x = 0, z = 2: Indirect BC/DE & (nn) loads ---
  DB      $02                     ; 1B: LD (BC),A       ***
  DB      $1A                     ; 1B: LD A,(DE)       ***
  DB      $22, $78, $56           ; 3B: LD (5678h),HL   ***
  DB      $2A, $BC, $9A           ; 3B: LD HL,(9ABCh)
  DB      $32, $F0, $DE           ; 3B: LD (DEF0h),A    ***
  DB      $3A, $21, $43           ; 3B: LD A,(4321h)    ***

  ; --- x = 0, z = 3: INC/DEC rp ---
  DB      $03                     ; 1B: INC BC          ***
  DB      $1B                     ; 1B: DEC DE

  ; --- x = 0, z = 4 & 5: INC/DEC r8 ---
  DB      $04                     ; 1B: INC B
  DB      $34                     ; 1B: INC (HL)
  DB      $0D                     ; 1B: DEC C
  DB      $3D                     ; 1B: DEC A

  ; --- x = 0, z = 6: LD r8,n ---
  DB      $06, $55                ; 2B: LD B,55h
  DB      $36, $AA                ; 2B: LD (HL),AAh

  ; --- x = 0, z = 7: Rotates & Flag ops ---
  DB      $07                     ; 1B: RLCA
  DB      $1F                     ; 1B: RRA
  DB      $27                     ; 1B: DAA
  DB      $2F                     ; 1B: CPL
  DB      $37                     ; 1B: SCF
  DB      $3F                     ; 1B: CCF

  ; --- x = 1: LD r,r' ---
  DB      $41                     ; 1B: LD B,C
  DB      $66                     ; 1B: LD H,(HL)
  DB      $77                     ; 1B: LD (HL),A
  DB      $7F                     ; 1B: LD A,A

  ; --- x = 2: ALU A,r8 ---
  DB      $80                     ; 1B: ADD A,B
  DB      $8E                     ; 1B: ADC A,(HL)
  DB      $97                     ; 1B: SUB A
  DB      $98                     ; 1B: SBC A,B
  DB      $A1                     ; 1B: AND C
  DB      $AA                     ; 1B: XOR D
  DB      $B3                     ; 1B: OR E
  DB      $BE                     ; 1B: CP (HL)

  ; --- x = 3: Control flow, Stack, I/O, ALU imm8, RST ---
  DB      $C0                     ; 1B: RET NZ       (CT_RET)
  DB      $F8                     ; 1B: RET M        (CT_RET)
  DB      $C9                     ; 1B: RET          (CT_RET)
  DB      $E9                     ; 1B: JP (HL)      (CT_IND)   ***
  DB      $C1                     ; 1B: POP BC
  DB      $F5                     ; 1B: PUSH AF
  DB      $C2, $34, $12           ; 3B: JP NZ,1234h  (CT_ABS)
  DB      $FA, $78, $56           ; 3B: JP M,5678h   (CT_ABS)
  DB      $C3, $BC, $9A           ; 3B: JP 9ABCh     (CT_ABS)
  DB      $D3, $64                ; 2B: OUT (64h),A
  DB      $DB, $81                ; 2B: IN A,(81h)
  DB      $C4, $10, $00           ; 3B: CALL NZ,0010h (CT_CALL)
  DB      $FC, $20, $00           ; 3B: CALL M,0020h  (CT_CALL)
  DB      $CD, $30, $00           ; 3B: CALL 0030h    (CT_CALL)
  DB      $C6, $01                ; 2B: ADD A,01h
  DB      $FE, $0D                ; 2B: CP 0Dh
  DB      $C7                     ; 1B: RST 00h      (CT_RST)
  DB      $FF                     ; 1B: RST 38h      (CT_RST)




DD/FD TEST CASES : IX/IY
========================


DD 00 DD 09 DD 11 34 12 DD 21 78 56 DD 22 BC 9A
DD 23 DD 24 DD 26 AA DD 27 DD 2A DE BC DD 2B DD 2D
DD 2E 55 DD 2F DD 30 02 DD 34 05 DD 35 FE DD 36 04
99 DD 37 DD 41 DD 44 DD 66 03 DD 74 03 DD 76 DD 80
DD 84 DD 8E 07 DD BF DD C9 DD CB 02 06 DD CB 02 46
DD CB 02 84 DD E1 DD E9 DD F5 DD F9 DD FD 21 00 10
DD ED 44 00


TEST_DD:
  ; --- x = 0 ($00..$3F) ---
  DB      $DD, $00                ; 2B: NOP                  (ignored prefix, _desc_1)
  DB      $DD, $09                ; 2B: ADD IX,BC            (x=0, z=1, q=1)
  DB      $DD, $11, $34, $12      ; 4B: LD DE,1234h          (ignored prefix, x=0, z=1, q=0)
  DB      $DD, $21, $78, $56      ; 4B: LD IX,5678h          (valid IX imm16)
  DB      $DD, $22, $BC, $9A      ; 4B: LD (9ABCh),IX        (valid IX store)
  DB      $DD, $23                ; 2B: INC IX               (valid IX inc)
  DB      $DD, $24                ; 2B: INC IXH              (undoc IXH)
  DB      $DD, $26, $AA           ; 3B: LD IXH,AAh           (undoc IXH imm8)
  DB      $DD, $27                ; 2B: DAA                  (ignored prefix, y=4, z=7!)
  DB      $DD, $2A, $DE, $BC      ; 4B: LD IX,(BCDEh)        (valid IX load)
  DB      $DD, $2B                ; 2B: DEC IX               (valid IX dec)
  DB      $DD, $2D                ; 2B: DEC IXL              (undoc IXL)
  DB      $DD, $2E, $55           ; 3B: LD IXL,55h           (undoc IXL imm8)
  DB      $DD, $2F                ; 2B: CPL                  (ignored prefix, y=5, z=7!)
  DB      $DD, $30, $02           ; 3B: JR NC,+02h           (ignored prefix, y=6, z=0!)
  DB      $DD, $34, $05           ; 3B: INC (IX+05h)         (valid (IX+d) inc)
  DB      $DD, $35, $FE           ; 3B: DEC (IX+FEh)         (valid (IX+d) dec)
  DB      $DD, $36, $04, $99      ; 4B: LD (IX+04h),99h      (valid (IX+d) imm8)
  DB      $DD, $37                ; 2B: SCF                  (ignored prefix, y=6, z=7!)

  ; --- x = 1 ($40..$7F) ---
  DB      $DD, $41                ; 2B: LD B,C               (ignored prefix, reg8)
  DB      $DD, $44                ; 2B: LD B,IXH             (undoc IXH)
  DB   *  $DD, $66, $03           ; 3B: LD H,(IX+03h)        (H stays H, not IXH!)
  DB      $DD, $74, $03           ; 3B: LD (IX+03h),H        (H stays H, not IXH!)
  DB      $DD, $76                ; 2B: HALT                 (ignored prefix, not LD (HL),(HL)!)

  ; --- x = 2 ($80..$BF) ---
  DB      $DD, $80                ; 2B: ADD A,B              (ignored prefix, z=0!)
  DB      $DD, $84                ; 2B: ADD A,IXH            (undoc IXH, z=4)
  DB      $DD, $8E, $07           ; 3B: ADC A,(IX+07h)       (valid (IX+d), z=6)
  DB   *  $DD, $BF                ; 2B: CP A                 (ignored prefix, z=7!)

  ; --- x = 3 ($C0..$FF) ---
  DB      $DD, $C9                ; 2B: RET                  (ignored prefix)
  DB      $DD, $CB, $02, $06      ; 4B: RLC (IX+02h)         (valid DDCB shift)
  DB      $DD, $CB, $02, $46      ; 4B: BIT 0,(IX+02h)       (valid DDCB bit)
  DB      $DD, $CB, $02, $84      ; 4B: RES 0,(IX+02h),H     (undoc DDCB copy-to-reg)
  DB      $DD, $E1                ; 2B: POP IX               (valid _desc_2)
  DB      $DD, $E9                ; 2B: JP (IX)              (valid CT_IND)
  DB      $DD, $F5                ; 2B: PUSH AF              (ignored prefix, _desc_2 miss!)
  DB      $DD, $F9                ; 2B: LD SP,IX             (valid _desc_2)

  ; --- Prefix chaining ---
  DB      $DD, $FD, $21, $00, $10 ; 5B: LD IY,1000h          (FD overrides DD)
  DB      $DD, $ED, $44           ; 3B: NEG                  (ED overrides DD)
  DB      $00                     ; End marker


ED TEST CASES
========================

ED 00 ED 3F ED C0 ED FF ED 40 ED 70 ED 78 ED 41
ED 71 ED 79 ED 42 ED 4A ED 72 ED 7A ED 43 34 12
ED 4B 78 56 ED 63 BC 9A ED 7B F0 DE ED 44 ED 7C
ED 45 ED 4D ED 55 ED 46 ED 4E ED 56 ED 5E ED 47
ED 4F ED 57 ED 5F ED 67 ED 6F ED 77 ED 7F ED 80
ED 9F ED A0 ED A1 ED A2 ED A3 ED A8 ED A9 ED AA
ED AB ED B0 ED B1 ED B2 ED B3 ED B8 ED B9 ED BA
ED BB 00

TEST_ED:
	; --- x = 0 ($00..$3F) & x = 3 ($C0..$FF): Invalid 2-byte NOPs ---
	DB      $ED, $00                ; 2B: (invalid ED x=0 -> 2-byte NOP)
	DB      $ED, $3F                ; 2B: (invalid ED x=0 -> 2-byte NOP)
	DB      $ED, $C0                ; 2B: (invalid ED x=3 -> 2-byte NOP)
	DB      $ED, $FF                ; 2B: (invalid ED x=3 -> 2-byte NOP)

	; --- x = 1, z = 0 ($40..$78 step 8): IN r,(C) & IN (C) ---
	DB      $ED, $40                ; 2B: IN B,(C)
	DB      $ED, $70                ; 2B: IN (C)              (y=6 -> flags only)
	DB      $ED, $78                ; 2B: IN A,(C)

	; --- x = 1, z = 1 ($41..$79 step 8): OUT (C),r & OUT (C),0 ---
	DB      $ED, $41                ; 2B: OUT (C),B
	DB      $ED, $71                ; 2B: OUT (C),0           (y=6 -> outputs 0)
	DB      $ED, $79                ; 2B: OUT (C),A

	; --- x = 1, z = 2 ($42..$7A step 8): SBC HL,rp & ADC HL,rp ---
	DB      $ED, $42                ; 2B: SBC HL,BC
	DB      $ED, $4A                ; 2B: ADC HL,BC
	DB      $ED, $72                ; 2B: SBC HL,SP
	DB      $ED, $7A                ; 2B: ADC HL,SP

	; --- x = 1, z = 3 ($43..$7B step 8): LD (nn),rp & LD rp,(nn) ---
	DB      $ED, $43, $34, $12      ; 4B: LD (1234h),BC
	DB      $ED, $4B, $78, $56      ; 4B: LD BC,(5678h)
	DB      $ED, $63, $BC, $9A      ; 4B: LD (9ABCh),HL
	DB      $ED, $7B, $F0, $DE      ; 4B: LD SP,(DEF0h)

	; --- x = 1, z = 4 ($44..$7C step 8): NEG ---
	DB      $ED, $44                ; 2B: NEG
	DB      $ED, $7C                ; 2B: NEG                 (undocumented duplicate)

	; --- x = 1, z = 5 ($45..$7D step 8): RETN & RETI ---
	DB      $ED, $45                ; 2B: RETN                (CT_RET)
	DB      $ED, $4D                ; 2B: RETI                (CT_RET)
	DB      $ED, $55                ; 2B: RETN                (undocumented duplicate)

	; --- x = 1, z = 6 ($46..$7E step 8): IM 0 / 0/1 / 1 / 2 ---
	DB      $ED, $46                ; 2B: IM 0
	DB      $ED, $4E                ; 2B: IM 0/1
	DB      $ED, $56                ; 2B: IM 1
	DB      $ED, $5E                ; 2B: IM 2

	; --- x = 1, z = 7 ($47..$7F step 8): LD I/R, RRD/RLD, NOP ---
	DB      $ED, $47                ; 2B: LD I,A
	DB      $ED, $4F                ; 2B: LD R,A
	DB      $ED, $57                ; 2B: LD A,I
	DB      $ED, $5F                ; 2B: LD A,R
	DB      $ED, $67                ; 2B: RRD
	DB      $ED, $6F                ; 2B: RLD
	DB      $ED, $77                ; 2B: NOP                 (undocumented)
	DB      $ED, $7F                ; 2B: NOP                 (undocumented)

	; --- x = 2 ($80..$BF): Invalid x=2 & All 16 Block Instructions ---
	DB      $ED, $80                ; 2B: NOP                 (invalid ED x=2, y < 4)
	DB      $ED, $9F                ; 2B: NOP                 (invalid ED x=2, y < 4)
	DB      $ED, $A0                ; 2B: LDI
	DB      $ED, $A1                ; 2B: CPI
	DB      $ED, $A2                ; 2B: INI
	DB      $ED, $A3                ; 2B: OUTI
	DB      $ED, $A8                ; 2B: LDD
	DB      $ED, $A9                ; 2B: CPD
	DB      $ED, $AA                ; 2B: IND
	DB      $ED, $AB                ; 2B: OUTD
	DB      $ED, $B0                ; 2B: LDIR
	DB      $ED, $B1                ; 2B: CPIR
	DB      $ED, $B2                ; 2B: INIR
	DB      $ED, $B3                ; 2B: OTIR
	DB      $ED, $B8                ; 2B: LDDR
	DB      $ED, $B9                ; 2B: CPDR
	DB      $ED, $BA                ; 2B: INDR
	DB      $ED, $BB                ; 2B: OTDR
	DB      $00                     ; End marker


CB TEST CASES
========================

CB 00 CB 0E CB 17 CB 19 CB 22 CB 2B CB 34 CB 3E
CB 3F CB 40 CB 46 CB 5D CB 7F CB 80 CB 96 CB BF
CB C0 CB EE CB FF 00

TEST_CB:
  ; --- x = 0 ($00..$3F): Rotates and Shifts (all 8 operations & operands) ---
  DB      $CB, $00                ; 2B: RLC B
  DB      $CB, $0E                ; 2B: RRC (HL)
  DB      $CB, $17                ; 2B: RL A
  DB      $CB, $19                ; 2B: RR C
  DB      $CB, $22                ; 2B: SLA D
  DB      $CB, $2B                ; 2B: SRA E
  DB      $CB, $34                ; 2B: SLL H                 (undocumented)
  DB      $CB, $3E                ; 2B: SRL (HL)
  DB      $CB, $3F                ; 2B: SRL A

  ; --- x = 1 ($40..$7F): BIT b,r ---
  DB      $CB, $40                ; 2B: BIT 0,B
  DB      $CB, $46                ; 2B: BIT 0,(HL)  **
  DB      $CB, $5D                ; 2B: BIT 3,L     **
  DB      $CB, $7F                ; 2B: BIT 7,A

  ; --- x = 2 ($80..$BF): RES b,r ---
  DB      $CB, $80                ; 2B: RES 0,B
  DB      $CB, $96                ; 2B: RES 2,(HL)  **
  DB      $CB, $BF                ; 2B: RES 7,A

  ; --- x = 3 ($C0..$FF): SET b,r ---
  DB      $CB, $C0                ; 2B: SET 0,B
  DB      $CB, $EE                ; 2B: SET 5,(HL)  **
  DB      $CB, $FF                ; 2B: SET 7,A

  DB      $00                     ; End marker
