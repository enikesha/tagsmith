;;; The ID3v1 genre list, which ID3v1 and ID3v2 genres ("(17)", "17") and MP4's gnre atom refer to by
;;; number.
(in-package #:tagsmith)

(defparameter +genres+
  (coerce
   '("Blues" "Classic Rock" "Country" "Dance" "Disco" "Funk" "Grunge" "Hip-Hop" "Jazz" "Metal"
     "New Age" "Oldies" "Other" "Pop" "R&B" "Rap" "Reggae" "Rock" "Techno" "Industrial"
     "Alternative" "Ska" "Death Metal" "Pranks" "Soundtrack" "Euro-Techno" "Ambient" "Trip-Hop" "Vocal"
     "Jazz+Funk" "Fusion" "Trance" "Classical" "Instrumental" "Acid" "House" "Game" "Sound Clip"
     "Gospel" "Noise" "Alternative Rock" "Bass" "Soul" "Punk" "Space" "Meditative" "Instrumental Pop"
     "Instrumental Rock" "Ethnic" "Gothic" "Darkwave" "Techno-Industrial" "Electronic" "Pop-Folk"
     "Eurodance" "Dream" "Southern Rock" "Comedy" "Cult" "Gangsta" "Top 40" "Christian Rap" "Pop/Funk"
     "Jungle" "Native American" "Cabaret" "New Wave" "Psychedelic" "Rave" "Showtunes" "Trailer"
     "Lo-Fi" "Tribal" "Acid Punk" "Acid Jazz" "Polka" "Retro" "Musical" "Rock & Roll" "Hard Rock"
     "Folk" "Folk Rock" "National Folk" "Swing" "Fast Fusion" "Bebop" "Latin" "Revival" "Celtic"
     "Bluegrass" "Avantgarde" "Gothic Rock" "Progressive Rock" "Psychedelic Rock" "Symphonic Rock"
     "Slow Rock" "Big Band" "Chorus" "Easy Listening" "Acoustic" "Humour" "Speech" "Chanson" "Opera"
     "Chamber Music" "Sonata" "Symphony" "Booty Bass" "Primus" "Porn Groove" "Satire" "Slow Jam"
     "Club" "Tango" "Samba" "Folklore" "Ballad" "Power Ballad" "Rhythmic Soul" "Freestyle" "Duet"
     "Punk Rock" "Drum Solo" "A Cappella" "Euro-House" "Dancehall" "Goa" "Drum & Bass" "Club-House"
     "Hardcore Techno" "Terror" "Indie" "Britpop" "Worldbeat" "Polsk Punk" "Beat"
     "Christian Gangsta Rap" "Heavy Metal" "Black Metal" "Crossover" "Contemporary Christian"
     "Christian Rock" "Merengue" "Salsa" "Thrash Metal" "Anime" "Jpop" "Synthpop" "Abstract"
     "Art Rock" "Baroque" "Bhangra" "Big Beat" "Breakbeat" "Chillout" "Downtempo" "Dub" "EBM"
     "Eclectic" "Electro" "Electroclash" "Emo" "Experimental" "Garage" "Global" "IDM" "Illbient"
     "Industro-Goth" "Jam Band" "Krautrock" "Leftfield" "Lounge" "Math Rock" "New Romantic"
     "Nu-Breakz" "Post-Punk" "Post-Rock" "Psytrance" "Shoegaze" "Space Rock" "Trop Rock"
     "World Music" "Neoclassical" "Audiobook" "Audio Theatre" "Neue Deutsche Welle" "Podcast"
     "Indie Rock" "G-Funk" "Dubstep" "Garage Rock" "Psybient")
   'simple-vector))

(defun genre-name (number)
  "The name of genre NUMBER, or NIL for a number past the list (255 is ID3v1's \"none\")."
  (and (typep number 'index) (< number (length +genres+)) (svref +genres+ number)))
