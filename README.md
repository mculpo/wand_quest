<div align="center">

<b>English</b> · <a href="README.pt-BR.md">Português</a>

# Wand Quest

<img src="docs/img/wandquest.gif" width="512" alt="Wand Quest: title screen, a stage being played and a stage being solved">

One mage, one wand and 20 stages of pushing blocks.<br>A puzzle game for the NES, written in 6502 Assembly.

<b><a href="https://github.com/mculpo/wand_quest/releases/latest">⬇ Download the ROM</a></b> · <b><a href="https://www.mateusculpo.com.br/wandquest/">▶ Watch the trailer</a></b>

</div>

## The game

The mage throws a stone ball. The block it hits slides until it meets a wall or another block. Get every block into a slot to finish the stage, and do not let the enemies touch you.

<table>
  <tr>
    <td align="center"><img src="site/img/pedra.png" width="200" alt="Stone"><br><b>Stone</b><br>Stages 1–5<br>2 blocks</td>
    <td align="center"><img src="site/img/cristal.png" width="200" alt="Crystal"><br><b>Crystal</b><br>Stages 6–10<br>3 blocks</td>
    <td align="center"><img src="site/img/madeira.png" width="200" alt="Wood"><br><b>Wood</b><br>Stages 11–15<br>4 blocks</td>
    <td align="center"><img src="site/img/metal.png" width="200" alt="Metal"><br><b>Metal</b><br>Stages 16–20<br>5 blocks</td>
  </tr>
</table>

### Enemies

Hit them with the stone ball or crush them with a block.

<table>
  <tr>
    <td align="center" width="200"><img src="docs/img/gosma.gif" width="64" alt=""><br><b>Slime</b><br>Slow, and sometimes stops</td>
    <td align="center" width="200"><img src="docs/img/morcego.gif" width="64" alt=""><br><b>Bat</b><br>The fastest of them all</td>
    <td align="center" width="200"><img src="docs/img/aranha.gif" width="64" alt=""><br><b>Spider</b><br>Runs, stops, runs again</td>
    <td align="center" width="200"><img src="docs/img/fantasma.gif" width="64" alt=""><br><b>Ghost</b><br>Slow, but walks through blocks</td>
  </tr>
</table>

### Controls

| Button | What it does |
|---|---|
| Start | Starts the game on the title screen |
| D-pad | Walks and chooses where to aim |
| B | Throws the stone ball |
| Select | Restarts the stage |
| Select + ← / → | Jumps to the previous or next stage |

## How to play

- **On a computer:** [download the ROM](https://github.com/mculpo/wand_quest/releases/latest) and open it in a NES emulator such as [FCEUX](https://fceux.com).
- **On a real NES:** put the ROM on a cartridge. It uses the simplest board there is (NROM, mapper 0), with no extra chip.

Stuck? Every solution is in [docs/SOLUCOES.md](docs/SOLUCOES.md) (in Portuguese, and full of spoilers).

<a href="https://www.mateusculpo.com.br/wandquest/"><img src="site/poster.jpg" width="512" alt="Trailer: a boy playing Wand Quest on an old TV"></a>

## Made to fit inside a NES

- **40 KB** for the whole game: 32 KB of code and data, 8 KB of graphics.
- **2 KB of RAM** shared by the map, blocks, enemies, mage and sound.
- **8 sprites per line:** blocks take turns being drawn first, so none stays hidden.
- **4 songs and 7 sound effects**, played by the console's own sound chip.

## Building

You need [cc65](https://cc65.github.io) and, to run it, [FCEUX](https://fceux.com). On Windows, in the project folder:

| Command | What it does |
|---|---|
| `.\makefile build` | Builds `wandquest.nes` |
| `.\makefile run` | Opens the ROM in FCEUX |
| `.\makefile clean` | Deletes the built files |

### Folders

| Folder | What is inside |
|---|---|
| `src/`, `inc/` | The game, in 6502 Assembly. Stages are drawn as text in `src/levels.asm` |
| `music/`, `sfx/` | Music and sound effects |
| `docs/` | The solution of every stage |
| `site/` | The [game website](https://www.mateusculpo.com.br/wandquest/) |

## Learn to make your own

I made Wand Quest after taking the [NES programming course from Pikuma](https://pikuma.com/courses/nes-game-programming-tutorial), taught by Gustavo Pezzi. If you want to make your own NES game, I recommend it.

## Credits

Made by [Mateus Culpo](https://www.mateusculpo.com.br/). Sound engine: [FamiStudio](https://famistudio.org), by Mathieu Gauthier.
