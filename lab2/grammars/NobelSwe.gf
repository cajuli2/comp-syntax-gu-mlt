concrete NobelSwe of Nobel = LabelsSwe ** open
  SyntaxSwe,
  ParadigmsSwe,
  SymbolicSwe,
  IrregSwe
in {

lincat
  Sentence = S ;
  Name = NP ;
  Date = Adv ;

lin
  BornSentence name country date =
    mkS pastTense (mkCl name (mkVP (mkVP born_VP (inAdv country)) date)) ;
    
  AwardSentence name award date =
    mkS pastTense (mkCl name (mkVP (mkVP get_V2 award) date)) ;
      
  DiedSentence name date =
    mkS pastTense (mkCl name (mkVP die_VP date)) ;

  FemaleName s = symb s ; -- use if your language needs gender agreement
  MaleName s =  symb s ; -- use if your language needs gender agreement
  StringName s =  symb s ;
  
  YearDate i = yearAdv <symb i : NP> ;

  he_Name = he_NP ;
  she_Name = she_NP ;
  they_Name = they_NP ;

oper
  inAdv : NP -> Adv = \np -> SyntaxSwe.mkAdv in_Prep np ;
  yearAdv : NP -> Adv = \np -> SyntaxSwe.mkAdv ( mkPrep "år" ) np ;
  born_VP : VP = mkVP (depV (mkV "föda" "födde" "fött")) ; -- depV
  die_VP = mkVP dö_V ; -- reference the equivalent in IrregSwe
  get_V2 = mkV2 få_V ; -- reference the equivalent in IrregSwe

}
