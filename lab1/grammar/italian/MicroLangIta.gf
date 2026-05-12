--# -path=.:../abstract
concrete MicroLangIta of MicroLang = open MicroResIta, Prelude in {

-----------------------------------------------------
---------------- Grammar part -----------------------
-----------------------------------------------------

  lincat
    Utt = {s : Str} ;
    
    S  = {s : Str} ;
    VP = {verb : Verb ; compl : Gender => Number => Str ; g: Gender ; n : Number} ; ---s special case of Mini
    Comp = {s : Gender => Number => Str ; g : Gender ; n : Number } ;
    Pron = {s : Case => Str ; a : Agreement ; g : Gender} ;
    Det = {s : Gender => Str ; n : Number} ;
    Prep = {s : Str} ;
    V = Verb ;
    V2 = Verb2 ;
    A = Adjective ;
    AP = Adjective ;
    Adv = {s : Str} ;

    N,
    CN
      = {s : Number => Str ; g : Gender } ; -- creating a record where number is flexible (either sg or pl), but gender will only have one assigned value


    NP = {s : Case => Str ; a : Agreement ; g : Gender } ;


  lin
    UttS s = s ;
    UttNP np = {s = np.s ! Acc} ;

    PredVPS np vp = {
      s = np.s ! Nom ++ vp.verb.s ! agr2vform np.a ++ vp.compl ! np.g ! (agr2num np.a)
      } ;
      
    UseV v = {
      verb = v ;
      compl = table {g => table {n => []}} ;
      g = Masc ; -- default to masc for now
      n = Sg -- default to sg for now
      } ;
      
    ComplV2 v2 np = {
      verb = v2 ;
      compl = table{ g => table { n => v2.c ++ np.s ! Acc} } ; -- NP object in the accusative, preposition first
      g = Masc ;
      n = Sg
      } ;
      
    UseComp comp = {
      verb = be_Verb ;     -- the verb is the copula "be"
      compl = comp.s ;
      g = comp.g ;
      n = comp.n
      } ;
      
    CompAP ap = {
      s = ap.s ;
      g = Masc ;
      n = Sg
    } ;
      
    AdvVP vp adv =
      vp ** {compl = table { g => table { n => adv.s ++ vp.compl ! g ! n} } } ;  -- fix order of "il fuoco è giallo già" to "il fuoco è già giallo"
      
    DetCN det cn = {
      s = \\c => det.s ! cn.g  ++ cn.s ! det.n ;
      g = cn.g ;
      a = Agr det.n ;
      } ;
      
    UsePron p = p ;
            
    a_Det = {s = table { Masc => "un" ; Fem => "una" } ; n = Sg} ;
    aPl_Det = {s = table { Masc => "dei" ; Fem => "delle" } ; n = Pl} ;
    the_Det = {s = table { Masc => "il" ; Fem => "la" } ; n = Sg} ;
    thePl_Det = {s = table { Masc => "i" ; Fem => "le" } ; n = Pl} ;  -- typo: used to say Sg instead of Pl
    
    UseN n = n ;
    
    AdjCN ap cn = {
      s = table {n => cn.s ! n ++ ap.s ! cn.g ! n } ; -- change the word order with respect to english. "La blu casa" (incorrect) becomes "La casa blu" (correct)
      -- note: the word order above is not always correct ... sometimes the adjective goes before the noun eg. "La bella festa"
      g = cn.g
      } ;

    PositA a = a ;

    PrepNP prep np = {s = prep.s ++ np.s ! Acc} ;

    in_Prep = {s = "in"} ;
    on_Prep = {s = "su"} ;
    with_Prep = {s = "con"} ;

    he_Pron = {
      s =  table { Nom => "lui" ; Acc => "lo"} ;
      a = Agr Sg ;
      g = Masc ;
      } ;
    she_Pron = {
      s = table {Nom => "lei" ; Acc => "la"} ;
      a = Agr Sg ;
      g = Fem ;
      } ;
    they_Pron = {
      s = table {Nom => "loro" ; Acc => "li"} ;
      a = Agr Pl ;
      g = Masc ;
      } ;

-----------------------------------------------------
---------------- Lexicon part -----------------------
-----------------------------------------------------

lin already_Adv = mkAdv "già" ;
lin animal_N = mkN "animale" Masc ;
lin apple_N = mkN "mela" Fem ;
lin baby_N = mkN "bimba" Fem;
lin bad_A = mkA "male" ;
lin beer_N = mkN "birra" Fem;
lin big_A = mkA "grande" ;
lin bike_N = mkN "bicicletta" Fem;
lin bird_N = mkN "uccello" Masc;
lin black_A = mkA "nero" ;
lin blood_N = mkN "sangue" "sangui" Masc;
lin blue_A = mkA "blu" ;
lin boat_N = mkN "barca" Fem ;
lin book_N = mkN "libro" Masc ;
lin boy_N = mkN "ragazzo" Masc ; 
lin bread_N = mkN "pane" Masc ;
lin break_V2 = mkV2 (mkV "rompere" ) ;
lin buy_V2 = mkV2 (mkV "comprare" ) ;
lin car_N = mkN "macchina" Fem;
lin cat_N = mkN "gatto" Masc;
lin child_N = mkN "bambino" Masc ;
lin city_N = mkN "città" "città" Fem ;
lin clean_A = mkA "pulito" ;
lin clever_A = mkA "astuto" ;
lin cloud_N = mkN "nuvola" Fem ;
lin cold_A = mkA "freddo" ;
lin come_V = mkV "venire" "vengo" "vieni" "viene" "veniamo" "venite" "vengono" ;
lin computer_N = mkN "computer" Masc ;
lin cow_N = mkN "mucca" Fem ;
lin dirty_A = mkA "sporco" ;
lin dog_N = mkN "cane" Masc ;
lin drink_V2 = mkV2 (mkV "bere" "bevo" "bevi" "beve" "beviamo" "bevete" "bevono") ;
lin eat_V2 = mkV2 (mkV "mangiare" ) ;
lin find_V2 = mkV2 (mkV "trovare" ) ;
lin fire_N = mkN "fuoco" Masc ;
lin fish_N = mkN "pesce" Masc ;
lin flower_N = mkN "fiore" Masc ;
lin friend_N = mkN "amico" Masc ;
lin girl_N = mkN "ragazza" Fem ;
lin good_A = mkA "buono" ;
lin go_V = mkV "andare" "vado" "vai" "va" "andiamo" "andate" "vanno";
lin grammar_N = mkN "grammatica" Fem ;
lin green_A = mkA "verde" ;
lin heavy_A = mkA "pesante" ;
lin horse_N = mkN "cavallo" Masc ;
lin hot_A = mkA "caldo" ;
lin house_N = mkN "casa" Fem ;
-- lin john_PN = mkPN "John" ;
lin jump_V = mkV "saltare" ;
lin kill_V2 = mkV2 "uccidere" ;
-- lin know_VS = mkVS (mkV "know" "knew" "known") ;
lin language_N = mkN "lingua" Fem ;
lin live_V = mkV "vivere" ;
lin love_V2 = mkV2 (mkV "amare") ;
lin man_N = mkN "uomo" Masc ;
lin milk_N = mkN "latte" "latte" Masc ; --- does not change form in plural
lin music_N = mkN "musica" "musiche" Fem ;
lin new_A = mkA "nuovo" ;
lin now_Adv = mkAdv "adesso" ;
lin old_A = mkA "vecchio" ;
-- lin paris_PN = mkPN "Paris" ;
lin play_V = mkV "giocare" "gioco" "giochi" "gioca" "giochiamo" "giocate" "giocano" ;
lin read_V2 = mkV2 (mkV "leggere" "leggo" "leggi" "legge" "leggiamo" "leggete" "leggono" ) ;
lin ready_A = mkA "pronto" ;
lin red_A = mkA "rosso" ;
lin river_N = mkN "fiume" Masc;
lin run_V = mkV "correre" "corro" "corri" "corre" "corriamo" "correte" "corrono";
lin sea_N = mkN "mare" Masc ;
lin see_V2 = mkV2 (mkV "vedere" "vedo" "vedi" "vede" "vediamo" "vedete" "vedono" ) ;
lin ship_N = mkN "nave" Fem ;
lin sleep_V = mkV "dormire" ;
lin small_A = mkA "piccolo" ;
lin star_N = mkN "stella" Fem ;
lin swim_V = mkV "nuotare" ;
lin teach_V2 = mkV2 (mkV "insegnare" ) ;
lin train_N = mkN "treno" Masc;
lin travel_V = mkV "viaggiare" ;
lin tree_N = mkN "albero" Masc ;
lin understand_V2 = mkV2 (mkV "comprendere" ) ;
lin wait_V2 = mkV2 "aspettare" ;
lin walk_V = mkV "camminare" ;
lin warm_A = mkA "tiepido" ;
lin water_N = mkN "acqua" Fem ;
lin white_A = mkA "bianco" ;
lin wine_N = mkN "vino" Masc;
lin woman_N = mkN "donna" "donne" Fem ;
lin yellow_A = mkA "giallo" ;
lin young_A = mkA "giovane" ;

---------------------------
-- Paradigms part ---------
---------------------------

oper
  mkN = overload {
    mkN : Str -> Gender -> N   -- predictable noun, e.g. car-cars, boy-boys, fly-flies, bush-bushes
      = \n, g -> lin N (smartNoun n g) ;
    mkN : Str -> Str -> Gender -> N  -- irregular noun, e.g. man-men
      = \sg, pl, g -> lin N (mkNoun sg pl g) ;
    } ;

  mkA = overload {
    mkA : Str -> A
      = \s -> lin A (smartAdjective s) ;
    mkA : Str -> Str -> Str -> Str -> Adjective
    = \rosso, rossa, rossi, rosse -> lin A (mkAdjective rosso rossa rossi rosse) ;
  } ;

  mkV = overload {
    mkV : (inf : Str) -> V  -- predictable verb, e.g. play-plays, cry-cries, wash-washes
      = \s -> lin V (smartVerb s) ;
    mkV : Str -> Str -> Str -> Str -> Str -> Str -> Str -> V  -- irregular verb, e.g. drink-drank-drunk
      = \inf, p1sg, p2sg, p3sg, p1pl, p2pl, p3pl ->
        lin V ( mkVerb inf ( table {
          Sg => table { P1  => p1sg ; P2  => p2sg ; P3  => p3sg } ;
          Pl => table { P1  => p1pl ; P2  => p2pl ; P3  => p3pl }
        })) ;
    } ;

  mkV2 = overload {
    mkV2 : Str -> V2          -- predictable verb with direct object, e.g. "wash"
      = \s   -> lin V2 (smartVerb s ** {c = []}) ;
    mkV2 : Str  -> Str -> V2  -- predictable verb with preposition, e.g. "wait - for"
      = \s,p -> lin V2 (smartVerb s ** {c = p}) ;
    mkV2 : V -> V2            -- any verb with direct object, e.g. "drink"
      = \v   -> lin V2 (v ** {c = []}) ;
    mkV2 : V -> Str -> V2     -- any verb with preposition
      = \v,p -> lin V2 (v ** {c = p}) ;
    } ;

  mkAdv : Str -> Adv
    = \s -> lin Adv {s = s} ;
  
  mkPrep : Str -> Prep
    = \s -> lin Prep {s = s} ;

}
