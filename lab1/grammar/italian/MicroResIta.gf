resource MicroResIta = open Prelude in {

param
  Number = Sg | Pl ;
  Case = Nom | Acc ;
  Gender = Masc | Fem ;
  Person = P1 | P2 | P3 ;

  Agreement = Agr Number ; ---s Person to be added


  -- all forms of normal Ita verbs, although not yet used in MiniGrammar
  -- note: I have only included present tense in the infinitive ... Did not have time to do the other tenses 
  VForm = Inf | Pres Number Person ; --- | Past | PastPart | PresPart ; 

oper

  agr2num : Agreement -> Number = \a -> case a of { Agr n => n } ;

  Noun : Type = {s : Number => Str ; g : Gender } ;

  mkNoun : Str -> Str -> Gender -> Noun = \sg,pl, g -> {
    s = table {Sg => sg ; Pl => pl} ;
    g = g
    } ;

  -- regNoun : Str -> Noun = \sg -> mkNoun sg (sg + "s") ;
  regNoun : Str -> Gender -> Noun = \sg, g -> case sg of {
    ragazz + ("a")  => mkNoun sg (ragazz + "e") g ;
    gatt + ("o")    => mkNoun sg (gatt + "i") g;
    _               => mkNoun sg (sg ) g -- note: some words do not change forms in plural, this is the catch-all for those words
  } ;

  -- smart paradigm
  smartNoun : Str -> Gender -> Noun = \sg, g -> case sg of {
    bar + ("ca")              => mkNoun sg ( bar + "che" ) g ;
    ("a") + nimal + ("e")     => mkNoun sg ("a" + nimal + "i" ) g ;
    pan + ("e")               => mkNoun sg (pan + "i") g ;
    fuo + ("co")              => mkNoun sg (fuo + "chi") g ;
    uo + ("mo")               => mkNoun sg (uo + "mini") g ;
    _                         => regNoun sg g
    } ;
    -- other endings:
    --- zione => zioni (la colazione => le colazioni)
    --- ga => ghe (la diga => le dighe)

  Adjective : Type = {s : Gender => Number => Str } ;

  mkAdjective : Str -> Str -> Str -> Str -> Adjective = \rosso, rossa, rossi, rosse -> { 
    s = table {
      Masc => table {
              Sg => rosso ;
              Pl => rossi
              } ; 
      Fem => table {
              Sg => rossa ;
              Pl => rosse
              }
      } ;
    } ;


  regAdjective : Str -> Adjective =
  \sg -> case sg of {
    ross + ("o")  => mkAdjective sg ( ross + "a" ) ( ross + "i" ) ( ross + "e" ) ;
    grand + ("e") => mkAdjective sg ( grand + "e" ) ( grand + "i" ) ( grand + "i" ) ;
    _             => mkAdjective sg sg sg sg
  } ;

  smartAdjective : Str -> Adjective = \sg -> case sg of {
    spor + ("co")     => mkAdjective sg ( spor + "ca" ) ( spor + "chi" ) ( spor + "che" ) ;
    gran + ("de")     => mkAdjective sg ( gran + "de" ) ( gran + "di" ) ( gran + "de" ) ;
    vec + ("chio")    => mkAdjective sg ( vec + "chia" ) ( vec + "chi" ) ( vec + "chie" ) ;
    _                 => regAdjective sg
    } ;

  Verb : Type = {s : VForm => Str} ;

  mkVerb : (inf : Str) -> (pres: Number => Person => Str) -> Verb
    = \inf, pres -> {
      s = table {
        Inf       => inf ;
        Pres n p  => pres ! n ! p
      }
    } ;

  regVerb : Str -> Verb = \inf -> case inf of {
    stem + "are" => mkVerb inf ( table {
      Sg => table { P1 => stem + "o" ; P2 => stem + "i" ; P3 => stem + "a" } ;
      Pl => table { P1 => stem + "iamo" ; P2 => stem + "ate" ; P3 => stem + "ano" }
    });
    stem + "ere" => mkVerb inf ( table {
      Sg => table { P1 => stem + "o" ; P2 => stem + "i" ; P3 => stem + "e" } ;
      Pl => table { P1 => stem + "iamo" ; P2 => stem + "ete" ; P3 => stem + "ono" }
    });
    stem + "ire" => mkVerb inf ( table {
      Sg => table { P1 => stem + "o" ; P2 => stem + "i" ; P3 => stem + "a" } ;
      Pl => table { P1 => stem + "iamo" ; P2 => stem + "ite" ; P3 => stem + "ono" }
    });
    _            => mkVerb inf ( table {
      Sg => table { P1 => inf ; P2 => inf ; P3 => inf } ;
      Pl => table { P1 => inf ; P2 => inf ; P3 => inf }
    })

  } ;

  -- regular verbs with predictable variations
  smartVerb : Str -> Verb = \inf -> case inf of {
    mang + "iare" => mkVerb inf ( table {
      Sg => table { P1 => mang + "io" ; P2 => mang + "i" ; P3 => mang + "ia" } ;
      Pl => table { P1 => mang + "iamo" ; P2 => mang + "iate" ; P3 => mang + "iano" }
    }) ;
    _             => regVerb inf
  } ;

  -- normal irregular verbs e.g. drink,drank,drunk
  irregVerb : (inf : Str) -> (pres: Number => Person => Str) -> Verb =
    \inf,pres -> mkVerb inf pres ;   

  -- two-place verb with "case" as preposition; for transitive verbs, c=[]
  Verb2 : Type = Verb ** {c : Str} ;

  be_Verb : Verb = mkVerb "essere" ( table {
    Sg => table { P1 => "sono" ; P2 => "sei"; P3 => "è" } ;
    Pl => table { P1 => "siamo" ; P2 => "siete"; P3 => "sono" }
  }) ; ---s to be generalized


---s a very simplified verb agreement function for Micro
  agr2vform : Agreement -> VForm = \a -> case a of {
    Agr Sg => Pres Sg P3 ;
    Agr Pl => Pres Pl P3
    } ;

}
