;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Tela de título
;;
;; O logo e o "START GAME" já vêm no nametable inicial
;; (BackgroundData.asm). Aqui ficam o que se mexe e o Start:
;;   - o mago parado no meio, com a animação de idle das fases;
;;   - um inimigo de cada tipo passeando na última linha da área de jogo, com
;;     o mesmo UpdateEnemies das fases;
;;   - o "START GAME" piscando no tempo do tema.
;; O Start usa a transição normal entre fases: o título se dissolve e a fase 1
;; é montada no lugar.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
.segment "CODE"

;; Fila do LevelMap onde os inimigos passeiam
TITLE_WALK_CELL = (LEVEL_ROW0 + LEVEL_H - 1) * 16 + LEVEL_COL0

;; Onde cada inimigo começa (índice = EnemyType - 1)
TitleEnemyX: .byte 48, 96, 144, 192

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Prepara a tela de título ao ligar o jogo (com a renderização desligada).
;; O LoadPlayer já deixou o mago parado e sem direção.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
.proc StartTitle
    lda #State::TITLESCREEN
    sta GameState
    lda #TIER_TITLE
    jsr QueueTierPalette

    lda #TILE_SOLID             ; Tudo é parede, menos a linha dos inimigos
    ldx #0
    FillMap:
        sta LevelMap,x
        inx
        bne FillMap
    lda #TILE_EMPTY
    ldx #LEVEL_W - 1
    WalkRow:
        sta LevelMap + TITLE_WALK_CELL,x
        dex
        bpl WalkRow

    lda #TITLE_WALK_CELL & $F0  ; Linha do mapa * 16 = Y em pixels
    sta ParamY
    ldy #MAX_ENEMIES            ; Y = tipo, do último para o primeiro
    Enemies:
        lda TitleEnemyX - 1,y
        sta ParamX
        tya
        jsr AddEnemy            ; Preserva Y
        dey
        bne Enemies

    lda #TITLE_MAGE_X
    sta PlayerX
    lda #TITLE_MAGE_Y
    sta PlayerY
    lda #1
    sta PlayerVisible

    lda #TITLE_BLINK
    sta StateTimer
    lda #0
    sta TitlePressed
    lda #SONG_THEME             ; Continua tocando na fase 1
    jmp PlayMusic
.endproc

.proc TextStartGame
    .byte "START GAME"
.endproc
.proc TextNoMenu                ; Apaga "START GAME" (mesmo tamanho)
    .byte "          "
.endproc

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Um frame da tela de título.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
.proc UpdateTitle
    jsr UpdateEnemies

    lda TitlePressed
    bne Pressed

    dec StateTimer
    bne :+
        lda #TITLE_BLINK
        sta StateTimer
    :
    lda PrevButtons             ; Start apertado agora (e não no frame anterior)?
    eor #$FF
    and Buttons
    and #BUTTON_START
    beq :+
        lda #TITLE_PRESS_TIME
        sta TitlePressed
        lda #Side::DOWN         ; O mago lança a magia, de frente
        sta PlayerSide
        lda #1
        sta CastActive
        lda #SFX_CAST
        jsr PlaySfx
    :
    lda StateTimer
    cmp #TITLE_BLINK_OFF + 1    ; C = 1: texto aceso
    jmp DrawMenu

    Pressed:
        dec TitlePressed
        bne :+
            lda #0
            jmp StartTransition ; Fase 1
        :
        lda TitlePressed        ; Pisca rápido: troca a cada 4 frames
        lsr
        lsr
        lsr                     ; C = bit 2

    DrawMenu:
        bcs Shown
        QUEUE_TEXT TextNoMenu, TITLE_MENU_ROW, (32 - .sizeof(TextNoMenu)) / 2
        rts
    Shown:
        QUEUE_TEXT TextStartGame, TITLE_MENU_ROW, (32 - .sizeof(TextStartGame)) / 2
        rts
.endproc
