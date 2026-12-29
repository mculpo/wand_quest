<div align="center">

<a href="README.md">English</a> · <b>Português</b>

# Wand Quest

<img src="docs/img/wandquest.gif" width="512" alt="Wand Quest: tela inicial, uma fase sendo jogada e uma fase resolvida">

Um mago, uma varinha e 20 fases de empurrar blocos.<br>Um jogo de puzzle para o NES, escrito em Assembly 6502.

<b><a href="https://github.com/mculpo/wand_quest/releases/latest">⬇ Baixar a ROM</a></b> · <b><a href="https://www.mateusculpo.com.br/wandquest/?lang=pt">▶ Ver o trailer</a></b>

</div>

## O jogo

O mago atira uma bola de pedra. O bloco atingido desliza até bater em uma parede ou em outro bloco. Leve cada bloco até um encaixe para terminar a fase, e não deixe os inimigos encostarem em você.

<table>
  <tr>
    <td align="center"><img src="site/img/pedra.png" width="200" alt="Pedra"><br><b>Pedra</b><br>Fases 1 a 5<br>2 blocos</td>
    <td align="center"><img src="site/img/cristal.png" width="200" alt="Cristal"><br><b>Cristal</b><br>Fases 6 a 10<br>3 blocos</td>
    <td align="center"><img src="site/img/madeira.png" width="200" alt="Madeira"><br><b>Madeira</b><br>Fases 11 a 15<br>4 blocos</td>
    <td align="center"><img src="site/img/metal.png" width="200" alt="Metal"><br><b>Metal</b><br>Fases 16 a 20<br>5 blocos</td>
  </tr>
</table>

### Inimigos

Acerte cada um com a bola de pedra ou esmague com um bloco.

<table>
  <tr>
    <td align="center" width="200"><img src="docs/img/gosma.gif" width="64" alt=""><br><b>Gosma</b><br>Anda devagar e às vezes para</td>
    <td align="center" width="200"><img src="docs/img/morcego.gif" width="64" alt=""><br><b>Morcego</b><br>É o mais rápido de todos</td>
    <td align="center" width="200"><img src="docs/img/aranha.gif" width="64" alt=""><br><b>Aranha</b><br>Corre, para e corre de novo</td>
    <td align="center" width="200"><img src="docs/img/fantasma.gif" width="64" alt=""><br><b>Fantasma</b><br>É lento, mas atravessa os blocos</td>
  </tr>
</table>

### Controles

| Botão | O que faz |
|---|---|
| Start | Começa o jogo na tela inicial |
| Direcional | Anda e escolhe para onde mirar |
| B | Atira a bola de pedra |
| Select | Reinicia a fase |
| Select + ← / → | Pula para a fase anterior ou a próxima |

## Como jogar

- **No computador:** [baixe a ROM](https://github.com/mculpo/wand_quest/releases/latest) e abra em um emulador de NES, como o [FCEUX](https://fceux.com).
- **Em um NES de verdade:** grave a ROM em um cartucho. Ela usa a placa mais simples que existe (NROM, mapper 0), sem chip extra.

Travou? Todas as soluções estão em [docs/SOLUCOES.md](docs/SOLUCOES.md) (cuidado, estraga a surpresa).

<a href="https://www.mateusculpo.com.br/wandquest/?lang=pt"><img src="site/poster.jpg" width="512" alt="Trailer: um menino jogando Wand Quest em uma TV antiga"></a>

## Feito para caber no NES

- **40 KB** para o jogo inteiro: 32 KB de código e dados e 8 KB de gráficos.
- **2 KB de RAM** divididos entre o mapa, os blocos, os inimigos, o mago e o som.
- **8 sprites por linha:** os blocos se revezam na ordem de desenho, para nenhum ficar sumido.
- **4 músicas e 7 efeitos sonoros**, tocados pelo chip de som do próprio console.

## Como compilar

Você precisa do [cc65](https://cc65.github.io) e, para rodar, do [FCEUX](https://fceux.com). No Windows, na pasta do projeto:

| Comando | O que faz |
|---|---|
| `.\makefile build` | Monta o `wandquest.nes` |
| `.\makefile run` | Abre a ROM no FCEUX |
| `.\makefile clean` | Apaga os arquivos gerados |

### Pastas

| Pasta | O que tem dentro |
|---|---|
| `src/`, `inc/` | O jogo, em Assembly 6502. As fases são desenhadas em texto em `src/levels.asm` |
| `music/`, `sfx/` | Músicas e efeitos sonoros |
| `docs/` | A solução de cada fase |
| `site/` | O [site do jogo](https://www.mateusculpo.com.br/wandquest/?lang=pt) |

## Aprenda a fazer o seu

Desenvolvi o Wand Quest depois de fazer o [curso de programação para NES da Pikuma](https://pikuma.com/courses/nes-game-programming-tutorial), com o professor Gustavo Pezzi. Se você quer criar o seu próprio jogo de NES, eu indico.

## Créditos

Feito por [Mateus Culpo](https://www.mateusculpo.com.br/?pt). Motor de som: [FamiStudio](https://famistudio.org), de Mathieu Gauthier.
