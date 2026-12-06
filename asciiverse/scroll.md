**YOU'VE ALWAYS BEEN A BOOKWORM. NOW YOU'RE STUCK ON A SCROLL.**

You landed here by accident, perusing volumes in the Great Library, and a scroll is no fit home for a self-respecting bookworm: no nooks, no crannies, no bindings to slip between. Worse, someone is reading it. The top keeps rolling up, crushingly tight, and if you are still up there when it does, you are rolled up with it. So you go down, the only way out, through the words.

You are the `@` at the head of a worm, and the writing is your maze. Slide through the white gaps between words. Bite into a letter and you swallow it, but a worm can only carry so much, and a belly full of letters leaves you wedged in a line of verse with the scroll closing in. Punctuation is tasty: an exclamation mark makes you longer, a comma gives you a burst of energy, and a full stop may bring a forgotten spell to mind. Some letters are moldy, some stun you so you cannot walk straight, and a fungal one covers you in spores. The parchment is old and full of little holes: press **d** and you dive through to the other side of the scroll, into a different text altogether.

The letters you swallow are also your magic. Swallow the right ones, type the spell, and the scroll gives way:

- **Vomit** empties a stomach too full of letters (greedy worm!)
- **Whiteout** clears the way ahead
- **Berzerk** makes you mad and strong enough to bash words aside
- **Reverse** turns you back to front, **Dream** lulls you into a lucid dream, **Wish** scatters any letter you like
- **Genocide Letter** wipes one letter off the scroll, and woe to the worm made of it
- **New** rewrites which letter casts which spell

And the scrolls are the real thing, three of them, back to back:

- **Easy**: a tutorial in the voice of the scroll itself, running into the full GPL, the game's own licence, with Coleridge on the back
- **Medium**: Coleridge's Rime of the Ancient Mariner and Kubla Khan, the lines of Xanadu shuffled, with Beowulf behind them
- **Hard**: Beowulf in John Lesslie Hall's translation, its lines cut loose into an endless saga, backed by the end of Joyce's Ulysses, Molly Bloom's great unpunctuated last sentence, which the scroll keeps spinning out, and on, and on, yes

Get off the bottom of the scroll and you have escaped. Easier said than read.

## Controls

- **h j k l** or the **arrow keys**: crawl; move into a letter to swallow it
- **d**: dive through a hole to the other side of the scroll
- **.**: wait a moment
- Type a spell's letters to cast it (the spell must be in your inventory and its letters in your stomach)
- **i**: spell inventory; **?**: help
- **Tab**: redraw the screen
- **Q**, then **y**: quit

To choose a scroll, crawl into the one you want on the first screen and press **d**.

## Options

- `scroll FILE`: turn any text file into a scroll and crawl through it; Scroll is a working pager, and reads what is piped into it as well
- `-r SEED`: a fixed shuffle for the scrolls (`0` keeps the texts in order)
- `-t SECONDS`: quit if no key is pressed for that long

## History

In March 2015 Joey Hess, best known for git-annex and years of work on Debian, set out to write his first roguelike in seven days for the 7DRL challenge. He began on a Saturday night with Haskell and ncurses, and blogged every evening: the scroll's level generation on day two, owing something to Nick Montfort and to Samuel Taylor Coleridge, movement at last on day three, a whole spell system on day five. On day six he put the game up on a telnet server for playtesters, fixed what they found overnight, and on the Friday evening added the victory dance and the level choice and declared the week a success with six hours to spare. No monsters were needed: "the scroll (and whoever is reading it) is the antagonist." One player wrote back that after ten minutes of it, reading on a Kindle, "you start thinking you're a worm looking for holes."

## Credits

- Scroll: [Joey Hess](https://joeyh.name/code/scroll/)
- Texts: Samuel Taylor Coleridge, Beowulf in John Lesslie Hall's translation, James Joyce, and the Free Software Foundation's GPL
- Haskell ncurses binding: John Millikin
- License: GPL-2.0-or-later
