-- This file is in the public domain.

module Level.Coleridge where

import Types
import Level.Shuffle
import Level.Help
import Rand

import System.Random

-- We start the level with the scroll already partly read;
-- somewhere in the middle of mariner1. Exact point is
-- random, as is order of mariner1's stanzas.
--
-- The user will probably flip to the help side,
-- and get through the tutorial easily. Then they will
-- eventually get stuck somewhere in the GPL, and flip
-- back to this side.
--
-- kubla is more interesting, being line-randomized
-- and harder, so it's nice if the user tends to end
-- up in it when they flip back. Or, with it just
-- coming into view. So, the amount of mariner1 that's
-- used is randomized with that in mind.
level :: Rand -> Level
level r = concat
	[ final (length tutorial + extra) $ concat $ rand mariner1body
	, concat $ rand mariner1end
	, concatMap rand kubla
	]
  where
	rand = withStdGen r asis shuffle
	extra = withStdGen r 10 (fst . randomR (1,20))
	final n = reverse . take n . reverse

kubla :: [Section String]
kubla = 
	[ FixedSection
	  [ ""
	  , "In Xanadu did Kubla Khan            |"
	  , "A stately pleasure-dome decree:"
	  , "Where Alph, the sacred river, ran"
	  , "Through caverns measureless to man"
	  , "  Down to a sunless sea."
	  ]
	, ShuffleableSection
	  [ "So twice five miles of fertile ground"
	  , "With walls and towers were girdled round;"
	  , "And there were gardens bright with sinuous rills,"
	  , "Where blossomed many an incense-bearing tree;"
	  , "And here were forests ancient as the hills,"
	  , "Enfolding sunny spots of greenery."
	  ]
	, FixedSection [""]
	, ShuffleableSection
	  [ "But oh! that deep romantic chasm which slanted"
	  , "Down the green hill athwart a cedarn cover!"
	  , "A savage place! as holy and enchanted"
	  , "As e’er beneath a waning moon was haunted"
	  , "By woman wailing for her demon-lover!"
	  , "And from this chasm, with ceaseless turmoil seething,"
	  , "As if this earth in fast thick pants were breathing,"
	  , "A mighty fountain momently was forced:"
	  , "Amid whose swift half-intermitted burst"
	  , "Huge fragments vaulted like rebounding hail,"
	  , "Or chaffy grain beneath the thresher’s flail:"
	  , "And mid these dancing rocks at once and ever"
	  , "It flung up momently the sacred river."
	  , "Five miles meandering with a mazy motion"
	  , "Through wood and dale the sacred river ran,"
	  , "Then reached the caverns measureless to man,"
	  , "And sank in tumult to a lifeless ocean;"
	  ]
	, FixedSection
	  [ "And ’mid this tumult Kubla heard from far"
	  , "Ancestral voices prophesying war!"
	  ]
	, ShuffleableSection
	  [ "  The shadow of the dome of pleasure"
	  , "  Floated midway on the waves;"
	  , "  Where was heard the mingled measure"
	  , "  From the fountain and the caves."
	  ]
	, FixedSection
	  [ "It was a miracle of rare device,"
	  , "A sunny pleasure-dome with caves of ice!"
	  , ""
	  ]
	, ShuffleableSection
	  [ "   A damsel with a dulcimer"
	  , "   In a vision once I saw:"
	  , "   It was an Abyssinian maid"
	  , "   And on her dulcimer she played,"
	  , "   Singing of Mount Abora."
	  , "   Could I revive within me"
	  , "   Her symphony and song,"
	  , "   To such a deep delight ’twould win me,"
	  ]
	, FixedSection
	  [ ""
	  , "That with music loud and long,"
	  , "I would build that dome in air,"
	  ]
	, ShuffleableSection
	  [ "That sunny dome! those caves of ice!"
	  , "And all who heard should see them there,"
	  , "And all should cry, Beware! Beware!"
	  , "His flashing eyes, his floating hair!"
	  , "Weave a circle round him thrice,"
	  ]
	, FixedSection
	  [ "And close your eyes with holy dread"
	  , "For he on honey-dew hath fed,"
	  , "And drunk the milk of Paradise."
	  ]
	, FixedSection
	  [ ""
	  , "|    ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~       |"
	  , "|                                  ||"
	  , "Then all the charm                  ||"
	  , "Is broken -- all that phantom-world so fair"
	  , "Vanishes, and a thousand circlets spread,"
	  , "And each mis-shape the other."
	  ]
	]

-- Short lines, so not too many choices, and easier to get stuck,
-- but not too long paragraphs.
mariner1body :: Section [String]
mariner1body = ShuffleableSection $ map (\l -> ("" : l))
	[ [ "It is an ancient Mariner,"
	  , "And he stoppeth one of three."
	  , "'By thy long grey beard and glittering eye,"
	  , "Now wherefore stopp'st thou me?'"
	  ]
	, [ "The Bridegroom's doors are opened wide,"
	  , "And I am next of kin;"
	  , "The guests are met, the feast is set:"
	  , "May'st hear the merry din.'"
	  ]
	, [ "He holds him with his skinny hand,"
	  , "'There was a ship,' quoth he."
	  , "'Hold off! unhand me, grey-beard loon!'"
	  , "Eftsoons his hand dropt he."
	  ]
	, [ "He holds him with his glittering eye-"
	  , "The Wedding-Guest stood still,"
	  , "And listens like a three years' child:"
	  , "The Mariner hath his will."
	  ]
	, [ "The Wedding-Guest sat on a stone:"
	  , "He cannot choose but hear;"
	  , "And thus spake on that ancient man,"
	  , "The bright-eyed Mariner."
	  ]
	, [ "The ship was cheered, the harbour cleared,"
	  , "Merrily did we drop"
	  , "Below the kirk, below the hill,"
	  , "Below the lighthouse top."
	  ]
	, [ "The Sun came up upon the left,"
	  , "Out of the sea came he!"
	  , "And he shone bright, and on the right"
	  , "Went down into the sea."
	  ]
	, [ "'Higher and higher every day,"
	  , "Till over the mast at noon-'"
	  , "The Wedding-Guest here beat his breast,"
	  , "For he heard the loud bassoon."
	  ]
	, [ "The bride hath paced into the hall,"
	  , "Red as a rose is she;"
	  , "Nodding their heads before her goes"
	  , "The merry minstrelsy."
	  ]
	, [ "The Wedding-Guest he beat his breast,"
	  , "Yet he cannot choose but hear;"
	  , "And thus spake on that ancient man,"
	  , "The bright-eyed Mariner."
	  ]
	, [ "And now the STORM-BLAST came, and he"
	  , "Was tyrannous and strong:"
	  , "He struck with his o'ertaking wings,"
	  , "And chased us south along."
	  ]
	, [ "With sloping masts and dipping prow,"
	  , "As who pursued with yell and blow"
	  , "Still treads the shadow of his foe,"
	  , "And forward bends his head,"
	  , "The ship drove fast, loud roared the blast,"
	  , "And southward aye we fled."
	  ]
	, [ "And now there came both mist and snow,"
	  , "And it grew wondrous cold:"
	  , "And ice, mast-high, came floating by,"
	  , "As green as emerald."
	  ]
	, [ "And through the drifts the snowy clifts"
	  , "Did send a dismal sheen:"
	  , "Nor shapes of men nor beasts we ken-"
	  , "The ice was all between."
	  ]
	, [ "The ice was here, the ice was there,"
	  , "The ice was all around:"
	  , "It cracked and growled, and roared and howled,"
	  , "Like noises in a swound!"
	  ]
	, [ "At length did cross an Albatross,"
	  , "Thorough the fog it came;"
	  , "As if it had been a Christian soul,"
	  , "We hailed it in God's name."
	  ]
	, [ "It ate the food it ne'er had eat,"
	  , "And round and round it flew."
	  , "The ice did split with a thunder-fit;"
	  , "The helmsman steered us through!"
	  ]
	, [ "And a good south wind sprung up behind;"
	  , "The Albatross did follow,"
	  , "And every day, for food or play,"
	  , "Came to the mariner's hollo!"
	  ]
	, [ "In mist or cloud, on mast or shroud,"
	  , "It perched for vespers nine;"
	  , "Whiles all the night, through fog-smoke white,"
	  , "Glimmered the white Moon-shine."
	  ]
	]
mariner1end :: Section [String]
mariner1end = FixedSection $ map (\l -> ("" : l))
	[ [ "'God save thee, ancient Mariner!"
	  , "From the fiends, that plague thee thus!-"
	  , "Why look'st thou so?'-With my cross-bow"
	  , "I shot the ALBATROSS. "
	  ]
	, [ "|               ~ ~ ~                   |"
	  ]
	]
