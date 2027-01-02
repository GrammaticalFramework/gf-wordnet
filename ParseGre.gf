concrete ParseGre of Parse =
  NounGre - [PPartNP, UseN2, RelNP, DetNP, NumDigits],
  VerbGre - [PassV2, ReflVP, ComplVV, SlashVV, SlashV2V, SlashV2VNP],
  AdjectiveGre - [ReflA2, CAdvAP, AdjOrd],
  AdverbGre - [ComparAdvAdj, ComparAdvAdjS, AdnCAdv],
  SentenceGre - [EmbedVP], QuestionGre, RelativeGre, ConjunctionGre,
  PhraseGre - [UttAP, UttVP], IdiomGre, TenseGre,
  NumeralGre - [num], PunctuationX, WordNetGre - [above_Prep, after_Prep, almost_AdA, almost_AdN, although_Subj, and_Conj, as_CAdv, at_least_AdN, because_Subj, before_Prep, behind_Prep, between_Prep, both7and_DConj, but_PConj, during_Prep, either7or_DConj, every_Det, everywhere_Adv, except_Prep, for_Prep, from_Prep, he_Pron, how8many_IDet, how_IAdv, i_Pron, if_Subj, it_Pron, less_CAdv, more_CAdv, no_Quant, only_Predet, or_Conj, please_Voc, she_Pron, somewhere_Adv, that_Quant, that_Subj, they_Pron, this_Quant, too_AdA, under_Prep, very_AdA, want_VV, we_Pron, when_IAdv, when_Subj, where_IAdv, which_IQuant, whoPl_IP, whoSg_IP, why_IAdv, with_Prep, without_Prep, youPl_Pron, youPol_Pron, youSg_Pron] ** open ResGre, Prelude, (S = StructuralGre) in {

flags coding = utf8 ;

lin
  above_Prep = S.above_Prep ;
  after_Prep = S.after_Prep ;
  almost_AdA = S.almost_AdA ;
  almost_AdN = S.almost_AdN ;
  although_Subj = S.although_Subj ;
  and_Conj = S.and_Conj ;
  as_CAdv = S.as_CAdv ;
  at_least_AdN = S.at_least_AdN ;
  because_Subj = S.because_Subj ;
  before_Prep = S.before_Prep ;
  behind_Prep = S.behind_Prep ;
  between_Prep = S.between_Prep ;
  both7and_DConj = S.both7and_DConj ;
  but_PConj = S.but_PConj ;
  during_Prep = S.during_Prep ;
  either7or_DConj = S.either7or_DConj ;
  every_Det = S.every_Det ;
  everywhere_Adv = S.everywhere_Adv ;
  except_Prep = S.except_Prep ;
  for_Prep = S.for_Prep ;
  from_Prep = S.from_Prep ;
  he_Pron = S.he_Pron ;
  how8many_IDet = S.how8many_IDet ;
  how_IAdv = S.how_IAdv ;
  i_Pron = S.i_Pron ;
  if_Subj = S.if_Subj ;
  it_Pron = S.it_Pron ;
  less_CAdv = S.less_CAdv ;
  more_CAdv = S.more_CAdv ;
  no_Quant = S.no_Quant ;
  only_Predet = S.only_Predet ;
  or_Conj = S.or_Conj ;
  please_Voc = S.please_Voc ;
  she_Pron = S.she_Pron ;
  somewhere_Adv = S.somewhere_Adv ;
  that_Quant = S.that_Quant ;
  that_Subj = S.that_Subj ;
  they_Pron = S.they_Pron ;
  this_Quant = S.this_Quant ;
  too_AdA = S.too_AdA ;
  under_Prep = S.under_Prep ;
  very_AdA = S.very_AdA ;
  want_VV = S.want_VV ;
  we_Pron = S.we_Pron ;
  when_IAdv = S.when_IAdv ;
  when_Subj = S.when_Subj ;
  where_IAdv = S.where_IAdv ;
  which_IQuant = S.which_IQuant ;
  whoPl_IP = S.whoPl_IP ;
  whoSg_IP = S.whoSg_IP ;
  why_IAdv = S.why_IAdv ;
  with_Prep = S.with_Prep ;
  without_Prep = S.without_Prep ;
  youPl_Pron = S.youPl_Pron ;
  youPol_Pron = S.youPol_Pron ;
  youSg_Pron = S.youSg_Pron ;
  -- Preserve the complement's polarity, aspect, clitics and agreement.
  ComplVV v ant pol vp = insertComplement (\\a =>
    "να" ++ (case <pol.p, vp.isNeg> of {
      <Neg, _> | <_, True> => "μην" ; _ => []
    }) ++ vp.clit ++ vp.clit2 ++
    (case ant.a of {
      Simul => agrV vp.v Con vp.voice vp.aspect ResGre.TPres a ;
      Anter => agrV auxVerb Con Active Perf ResGre.TPres a ++ vp.v.s ! VNonFinite vp.voice
    }) ++ vp.comp ! a) (predV v) ;
  PassVPSlash vp = vp ** {voice = Passive} ;
  num x = x ;
  TPastSimple = TenseGre.TPast ;
  gen_Quant = NounGre.DefArt ;
  UttAP p ap = {s = case p.a of {Ag g n _ => ap.s ! Posit ! g ! n ! Nom}} ;
  PhrUttMark pconj utt voc mark = {s = pconj.s ++ utt.s ++ voc.s ++ SOFT_BIND ++ mark.s} ;
}
