;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Som: músicas e efeitos (engine FamiStudio, src/audioengine.asm)
;;
;; O engine não pode ser chamado ao mesmo tempo pelo loop e pela NMI (ele
;; usa os mesmos temporários). Então o jogo só PEDE os sons (PlayMusic e
;; PlaySfx guardam o pedido) e a NMI, uma vez por frame, atende os pedidos e
;; roda o famistudio_update (UpdateAudio).
;;
;; As músicas estão em music/wandquest.asm e os efeitos em
;; sfx/wandquest_sfx.asm; os números, em src/audio_ids.inc (SONG_*, SFX_*).
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
.segment "CODE"

NO_REQUEST = $FF

;; Stream de cada efeito: 0 = a magia e o texto, 1 = impactos (assim a magia
;; e o bloco batendo podem tocar juntos)
SfxStream:
    .byte FAMISTUDIO_SFX_CH0        ; SFX_CAST
    .byte FAMISTUDIO_SFX_CH1        ; SFX_WALL
    .byte FAMISTUDIO_SFX_CH1        ; SFX_PUSH
    .byte FAMISTUDIO_SFX_CH1        ; SFX_SLOT
    .byte FAMISTUDIO_SFX_CH1        ; SFX_STOP
    .byte FAMISTUDIO_SFX_CH1        ; SFX_ENEMY
    .byte FAMISTUDIO_SFX_CH0        ; SFX_TEXT

;; Liga o engine com as músicas e os efeitos (antes de ligar a NMI).
.proc InitAudio
    lda #1                          ; NTSC
    ldx #<music_data_wand_quest
    ldy #>music_data_wand_quest
    jsr famistudio_init
    ldx #<sounds
    ldy #>sounds
    jsr famistudio_sfx_init
    lda #NO_REQUEST
    sta MusicRequest
    sta SfxRequest0
    sta SfxRequest1
    sta CurrentSong
    rts
.endproc

;; Pede a música A. O tema não recomeça se já está tocando (ele continua de
;; uma fase para a outra). Preserva X e Y.
.proc PlayMusic
    cmp #SONG_THEME
    bne :+
    cmp CurrentSong
    beq Done
    :
    sta CurrentSong
    sta MusicRequest
Done:
    rts
.endproc

;; Pede o efeito A (no stream dele). Preserva X e Y.
.proc PlaySfx
    sta AudioTemp
    tya
    pha
    ldy AudioTemp
    lda SfxStream,y
    bne :+
        sty SfxRequest0             ; Stream 0 (FAMISTUDIO_SFX_CH0 = 0)
        jmp Done
    :
        sty SfxRequest1
    Done:
    pla
    tay
    rts
.endproc

;; NMI: atende os pedidos e avança o som um frame.
.proc UpdateAudio
    lda MusicRequest
    cmp #NO_REQUEST
    beq :+
        jsr famistudio_music_play
        lda #NO_REQUEST
        sta MusicRequest
    :
    lda SfxRequest0
    cmp #NO_REQUEST
    beq :+
        ldx #FAMISTUDIO_SFX_CH0
        jsr famistudio_sfx_play
        lda #NO_REQUEST
        sta SfxRequest0
    :
    lda SfxRequest1
    cmp #NO_REQUEST
    beq :+
        ldx #FAMISTUDIO_SFX_CH1
        jsr famistudio_sfx_play
        lda #NO_REQUEST
        sta SfxRequest1
    :
    jmp famistudio_update
.endproc
