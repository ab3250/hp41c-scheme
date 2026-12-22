;;;; unitex-named-chars.scm  -*- Scheme -*-
;;;; Kon Lovett, Sep '20

;; Issues
;;
;; - /.../ to protect `:' from keyword interpretation, to set-out from other
;; named characters, & to bracket other special characters. Use of `/' to echo
;; `\' but otherwise arbitrary.
;;
;; - '|...| for uniformity but usually not required
;;
;; - no combined code-points
;;
;; - #\/^(/| & #\/^)/| are unusable: (print (char-name '|^(|)) NOT (print #\/^(/)

(module unitex-named-chars ()

(import scheme (only (chicken base) char-name))

; ¡	Inverted Exclamation Mark
(char-name '|exclamdown| (integer->char #x000A1))
; ¢ Cent Sign
(char-name '|cent| (integer->char #x000A2))
; £	Pound Sign
(char-name '|sterling| (integer->char #x000A3))
; ¥	Yen Sign
(char-name '|yen| (integer->char #x000A5))
; ¦	Broken Bar / Broken Vertical Bar
(char-name '|brokenbar| (integer->char #x000A6))
; §	Section Sign
(char-name '|/S/| (integer->char #x000A7))
; ©	Copyright Sign
(char-name '|copyright| (integer->char #x000A9))
; ©	Copyright Sign
(char-name '|:copyright:| (integer->char #x000A9))
; ª	Feminine Ordinal Indicator
(char-name '|ordfeminine| (integer->char #x000AA))
; ¬	Not Sign
(char-name '|neg| (integer->char #x000AC))
; ®	Registered Sign / Registered Trade Mark Sign
(char-name '|circledR| (integer->char #x000AE))
; ®	Registered Sign / Registered Trade Mark Sign
(char-name '|:registered:| (integer->char #x000AE))
; ¯	Macron / Spacing Macron
(char-name '|highminus| (integer->char #x000AF))
; °	Degree Sign
(char-name '|degree| (integer->char #x000B0))
; ±	Plus-Minus Sign / Plus-Or-Minus Sign
(char-name '|pm| (integer->char #x000B1))
; ²	Superscript Two / Superscript Digit Two
(char-name '|^2| (integer->char #x000B2))
; ³	Superscript Three / Superscript Digit Three
(char-name '|^3| (integer->char #x000B3))
; ¶	Pilcrow Sign / Paragraph Sign
(char-name '|/P/| (integer->char #x000B6))
; ·	Middle Dot
(char-name '|cdotp| (integer->char #x000B7))
; ¹	Superscript One / Superscript Digit One
(char-name '|^1| (integer->char #x000B9))
; º	Masculine Ordinal Indicator
(char-name '|ordmasculine| (integer->char #x000BA))
; ¼	Vulgar Fraction One Quarter / Fraction One Quarter
(char-name '|1/4| (integer->char #x000BC))
; ½	Vulgar Fraction One Half / Fraction One Half
(char-name '|1/2| (integer->char #x000BD))
; ¾	Vulgar Fraction Three Quarters / Fraction Three Quarters
(char-name '|3/4| (integer->char #x000BE))
; ¿	Inverted Question Mark
(char-name '|questiondown| (integer->char #x000BF))
; Å	Latin Capital Letter A With Ring Above / Latin Capital Letter A Ring
(char-name '|AA| (integer->char #x000C5))
; Æ	Latin Capital Letter Ae / Latin Capital Letter A E
(char-name '|AE| (integer->char #x000C6))
; Ð	Latin Capital Letter Eth
(char-name '|DH| (integer->char #x000D0))
; ×	Multiplication Sign
(char-name '|times| (integer->char #x000D7))
; Ø	Latin Capital Letter O With Stroke / Latin Capital Letter O Slash
(char-name '|/O/| (integer->char #x000D8))
; Þ	Latin Capital Letter Thorn
(char-name '|TH| (integer->char #x000DE))
; ß	Latin Small Letter Sharp S
(char-name '|ss| (integer->char #x000DF))
; å	Latin Small Letter A With Ring Above / Latin Small Letter A Ring
(char-name '|aa| (integer->char #x000E5))
; æ	Latin Small Letter Ae / Latin Small Letter A E
(char-name '|ae| (integer->char #x000E6))
; ð	Latin Small Letter Eth
(char-name '|eth| (integer->char #x000F0))
; ð	Latin Small Letter Eth
(char-name '|dh| (integer->char #x000F0))
; ÷	Division Sign
(char-name '|div| (integer->char #x000F7))
; ø	Latin Small Letter O With Stroke / Latin Small Letter O Slash
(char-name '|/o/| (integer->char #x000F8))
; þ	Latin Small Letter Thorn
(char-name '|th| (integer->char #x000FE))
; Đ	Latin Capital Letter D With Stroke / Latin Capital Letter D Bar
(char-name '|DJ| (integer->char #x00110))
; đ	Latin Small Letter D With Stroke / Latin Small Letter D Bar
(char-name '|dj| (integer->char #x00111))
; ħ	Latin Small Letter H With Stroke / Latin Small Letter H Bar
(char-name '|hbar| (integer->char #x00127))
; ı	Latin Small Letter Dotless I
(char-name '|imath| (integer->char #x00131))
; Ł	Latin Capital Letter L With Stroke / Latin Capital Letter L Slash
(char-name '|/L/| (integer->char #x00141))
; ł	Latin Small Letter L With Stroke / Latin Small Letter L Slash
(char-name '|/l/| (integer->char #x00142))
; Ŋ	Latin Capital Letter Eng
(char-name '|NG| (integer->char #x0014A))
; ŋ	Latin Small Letter Eng
(char-name '|ng| (integer->char #x0014B))
; Œ	Latin Capital Ligature Oe / Latin Capital Letter O E
(char-name '|OE| (integer->char #x00152))
; œ	Latin Small Ligature Oe / Latin Small Letter O E
(char-name '|oe| (integer->char #x00153))
; ƕ	Latin Small Letter Hv / Latin Small Letter H V
(char-name '|hvlig| (integer->char #x00195))
; ƞ	Latin Small Letter N With Long Right Leg
(char-name '|nrleg| (integer->char #x0019E))
; Ƶ	Latin Capital Letter Z With Stroke / Latin Capital Letter Z Bar
(char-name '|Zbar| (integer->char #x001B5))
; ǂ	Latin Letter Alveolar Click / Latin Letter Pipe Double Bar
(char-name '|doublepipe| (integer->char #x001C2))
; ȷ	Latin Small Letter Dotless J
(char-name '|jmath| (integer->char #x00237))
; ɐ	Latin Small Letter Turned A
(char-name '|trna| (integer->char #x00250))
; ɒ	Latin Small Letter Turned Alpha / Latin Small Letter Turned Script A
(char-name '|trnsa| (integer->char #x00252))
; ɔ	Latin Small Letter Open O
(char-name '|openo| (integer->char #x00254))
; ɖ	Latin Small Letter D With Tail / Latin Small Letter D Retroflex Hook
(char-name '|rtld| (integer->char #x00256))
; ə	Latin Small Letter Schwa
(char-name '|schwa| (integer->char #x00259))
; ɣ	Latin Small Letter Gamma
(char-name '|pgamma| (integer->char #x00263))
; ɤ	Latin Small Letter Rams Horn / Latin Small Letter Baby Gamma
(char-name '|pbgam| (integer->char #x00264))
; ɥ	Latin Small Letter Turned H
(char-name '|trnh| (integer->char #x00265))
; ɬ	Latin Small Letter L With Belt / Latin Small Letter L Belt
(char-name '|btdl| (integer->char #x0026C))
; ɭ	Latin Small Letter L With Retroflex Hook / Latin Small Letter L Retroflex Hook
(char-name '|rtll| (integer->char #x0026D))
; ɯ	Latin Small Letter Turned M
(char-name '|trnm| (integer->char #x0026F))
; ɰ	Latin Small Letter Turned M With Long Leg
(char-name '|trnmlr| (integer->char #x00270))
; ɱ	Latin Small Letter M With Hook / Latin Small Letter M Hook
(char-name '|ltlmr| (integer->char #x00271))
; ɲ	Latin Small Letter N With Left Hook / Latin Small Letter N Hook
(char-name '|ltln| (integer->char #x00272))
; ɳ	Latin Small Letter N With Retroflex Hook / Latin Small Letter N Retroflex Hook
(char-name '|rtln| (integer->char #x00273))
; ɷ	Latin Small Letter Closed Omega
(char-name '|clomeg| (integer->char #x00277))
; ɸ	Latin Small Letter Phi
(char-name '|ltphi| (integer->char #x00278))
; ɹ	Latin Small Letter Turned R
(char-name '|trnr| (integer->char #x00279))
; ɺ	Latin Small Letter Turned R With Long Leg
(char-name '|trnrl| (integer->char #x0027A))
; ɻ	Latin Small Letter Turned R With Hook / Latin Small Letter Turned R Hook
(char-name '|rttrnr| (integer->char #x0027B))
; ɼ	Latin Small Letter R With Long Leg
(char-name '|rl| (integer->char #x0027C))
; ɽ	Latin Small Letter R With Tail / Latin Small Letter R Hook
(char-name '|rtlr| (integer->char #x0027D))
; ɾ	Latin Small Letter R With Fishhook / Latin Small Letter Fishhook R
(char-name '|fhr| (integer->char #x0027E))
; ʂ	Latin Small Letter S With Hook / Latin Small Letter S Hook
(char-name '|rtls| (integer->char #x00282))
; ʃ	Latin Small Letter Esh
(char-name '|esh| (integer->char #x00283))
; ʇ	Latin Small Letter Turned T
(char-name '|trnt| (integer->char #x00287))
; ʈ	Latin Small Letter T With Retroflex Hook / Latin Small Letter T Retroflex Hook
(char-name '|rtlt| (integer->char #x00288))
; ʊ	Latin Small Letter Upsilon
(char-name '|pupsil| (integer->char #x0028A))
; ʋ	Latin Small Letter V With Hook / Latin Small Letter Script V
(char-name '|pscrv| (integer->char #x0028B))
; ʌ	Latin Small Letter Turned V
(char-name '|invv| (integer->char #x0028C))
; ʍ	Latin Small Letter Turned W
(char-name '|invw| (integer->char #x0028D))
; ʎ	Latin Small Letter Turned Y
(char-name '|trny| (integer->char #x0028E))
; ʐ	Latin Small Letter Z With Retroflex Hook / Latin Small Letter Z Retroflex Hook
(char-name '|rtlz| (integer->char #x00290))
; ʒ	Latin Small Letter Ezh / Latin Small Letter Yogh
(char-name '|yogh| (integer->char #x00292))
; ʔ	Latin Letter Glottal Stop
(char-name '|glst| (integer->char #x00294))
; ʕ	Latin Letter Pharyngeal Voiced Fricative / Latin Letter Reversed Glottal Stop
(char-name '|reglst| (integer->char #x00295))
; ʖ	Latin Letter Inverted Glottal Stop
(char-name '|inglst| (integer->char #x00296))
; ʞ	Latin Small Letter Turned K
(char-name '|turnk| (integer->char #x0029E))
; ʤ	Latin Small Letter Dezh Digraph / Latin Small Letter D Yogh
(char-name '|dyogh| (integer->char #x002A4))
; ʧ	Latin Small Letter Tesh Digraph / Latin Small Letter T Esh
(char-name '|tesh| (integer->char #x002A7))
; ʰ	Modifier Letter Small H
(char-name '|^h| (integer->char #x002B0))
; ʲ	Modifier Letter Small J
(char-name '|^j| (integer->char #x002B2))
; ʳ	Modifier Letter Small R
(char-name '|^r| (integer->char #x002B3))
; ʷ	Modifier Letter Small W
(char-name '|^w| (integer->char #x002B7))
; ʸ	Modifier Letter Small Y
(char-name '|^y| (integer->char #x002B8))
; ʼ	Modifier Letter Apostrophe
(char-name '|rasp| (integer->char #x002BC))
; ˈ	Modifier Letter Vertical Line
(char-name '|verts| (integer->char #x002C8))
; ˌ	Modifier Letter Low Vertical Line
(char-name '|verti| (integer->char #x002CC))
; ː	Modifier Letter Triangular Colon
(char-name '|lmrk| (integer->char #x002D0))
; ˑ	Modifier Letter Half Triangular Colon
(char-name '|hlmrk| (integer->char #x002D1))
; ˒	Modifier Letter Centred Right Half Ring / Modifier Letter Centered Right Half Ring
(char-name '|sbrhr| (integer->char #x002D2))
; ˓	Modifier Letter Centred Left Half Ring / Modifier Letter Centered Left Half Ring
(char-name '|sblhr| (integer->char #x002D3))
; ˔	Modifier Letter Up Tack
(char-name '|rais| (integer->char #x002D4))
; ˕	Modifier Letter Down Tack
(char-name '|low| (integer->char #x002D5))
; ˘	Breve / Spacing Breve
(char-name '|/u/| (integer->char #x002D8))
; ˜	Small Tilde / Spacing Tilde
(char-name '|tildelow| (integer->char #x002DC))
; ˡ	Modifier Letter Small L
(char-name '|^l| (integer->char #x002E1))
; ˢ	Modifier Letter Small S
(char-name '|^s| (integer->char #x002E2))
; ˣ	Modifier Letter Small X
(char-name '|^x| (integer->char #x002E3))
; ̀	Combining Grave Accent / Non-Spacing Grave
(char-name '|grave| (integer->char #x00300))
; ́	Combining Acute Accent / Non-Spacing Acute
(char-name '|acute| (integer->char #x00301))
; ̂	Combining Circumflex Accent / Non-Spacing Circumflex
(char-name '|hat| (integer->char #x00302))
; ̃	Combining Tilde / Non-Spacing Tilde
(char-name '|tilde| (integer->char #x00303))
; ̄	Combining Macron / Non-Spacing Macron
(char-name '|bar| (integer->char #x00304))
; ̅	Combining Overline / Non-Spacing Overscore
(char-name '|overbar| (integer->char #x00305))
; ̆	Combining Breve / Non-Spacing Breve
(char-name '|breve| (integer->char #x00306))
; ̇	Combining Dot Above / Non-Spacing Dot Above
(char-name '|dot| (integer->char #x00307))
; ̈	Combining Diaeresis / Non-Spacing Diaeresis
(char-name '|ddot| (integer->char #x00308))
; ̉	Combining Hook Above / Non-Spacing Hook Above
(char-name '|ovhook| (integer->char #x00309))
; ̊	Combining Ring Above / Non-Spacing Ring Above
(char-name '|ocirc| (integer->char #x0030A))
; ̋	Combining Double Acute Accent / Non-Spacing Double Acute
(char-name '|/H/| (integer->char #x0030B))
; ̌	Combining Caron / Non-Spacing Hacek
(char-name '|check| (integer->char #x0030C))
; ̐	Combining Candrabindu / Non-Spacing Candrabindu
(char-name '|candra| (integer->char #x00310))
; ̒	Combining Turned Comma Above / Non-Spacing Turned Comma Above
(char-name '|oturnedcomma| (integer->char #x00312))
; ̕	Combining Comma Above Right / Non-Spacing Comma Above Right
(char-name '|ocommatopright| (integer->char #x00315))
; ̚	Combining Left Angle Above / Non-Spacing Left Angle Above
(char-name '|droang| (integer->char #x0031A))
; ̡	Combining Palatalized Hook Below / Non-Spacing Palatalized Hook Below
(char-name '|palh| (integer->char #x00321))
; ̢	Combining Retroflex Hook Below / Non-Spacing Retroflex Hook Below
(char-name '|rh| (integer->char #x00322))
; ̧	Combining Cedilla / Non-Spacing Cedilla
(char-name '|/c/| (integer->char #x00327))
; ̨	Combining Ogonek / Non-Spacing Ogonek
(char-name '|/k/| (integer->char #x00328))
; ̪	Combining Bridge Below / Non-Spacing Bridge Below
(char-name '|sbbrg| (integer->char #x0032A))
; ̰	Combining Tilde Below / Non-Spacing Tilde Below
(char-name '|wideutilde| (integer->char #x00330))
; ̲	Combining Low Line / Non-Spacing Underscore
(char-name '|underbar| (integer->char #x00332))
; ̶	Combining Long Stroke Overlay / Non-Spacing Long Bar Overlay
(char-name '|strike| (integer->char #x00336))
; ̶	Combining Long Stroke Overlay / Non-Spacing Long Bar Overlay
(char-name '|sout| (integer->char #x00336))
; ̸	Combining Long Solidus Overlay / Non-Spacing Long Slash Overlay
(char-name '|not| (integer->char #x00338))
; ͍	Combining Left Right Arrow Below
(char-name '|underleftrightarrow| (integer->char #x0034D))
; Α	Greek Capital Letter Alpha
(char-name '|Alpha| (integer->char #x00391))
; Β	Greek Capital Letter Beta
(char-name '|Beta| (integer->char #x00392))
; Γ	Greek Capital Letter Gamma
(char-name '|Gamma| (integer->char #x00393))
; Δ	Greek Capital Letter Delta
(char-name '|Delta| (integer->char #x00394))
; Ε	Greek Capital Letter Epsilon
(char-name '|Epsilon| (integer->char #x00395))
; Ζ	Greek Capital Letter Zeta
(char-name '|Zeta| (integer->char #x00396))
; Η	Greek Capital Letter Eta
(char-name '|Eta| (integer->char #x00397))
; Θ	Greek Capital Letter Theta
(char-name '|Theta| (integer->char #x00398))
; Ι	Greek Capital Letter Iota
(char-name '|Iota| (integer->char #x00399))
; Κ	Greek Capital Letter Kappa
(char-name '|Kappa| (integer->char #x0039A))
; Λ	Greek Capital Letter Lamda / Greek Capital Letter Lambda
(char-name '|Lambda| (integer->char #x0039B))
; Μ	Greek Capital Letter Mu
(char-name '|upMu| (integer->char #x0039C))
; Ν	Greek Capital Letter Nu
(char-name '|upNu| (integer->char #x0039D))
; Ξ	Greek Capital Letter Xi
(char-name '|Xi| (integer->char #x0039E))
; Ο	Greek Capital Letter Omicron
(char-name '|upOmicron| (integer->char #x0039F))
; Π	Greek Capital Letter Pi
(char-name '|Pi| (integer->char #x003A0))
; Ρ	Greek Capital Letter Rho
(char-name '|Rho| (integer->char #x003A1))
; Σ	Greek Capital Letter Sigma
(char-name '|Sigma| (integer->char #x003A3))
; Τ	Greek Capital Letter Tau
(char-name '|Tau| (integer->char #x003A4))
; Υ	Greek Capital Letter Upsilon
(char-name '|Upsilon| (integer->char #x003A5))
; Φ	Greek Capital Letter Phi
(char-name '|Phi| (integer->char #x003A6))
; Χ	Greek Capital Letter Chi
(char-name '|Chi| (integer->char #x003A7))
; Ψ	Greek Capital Letter Psi
(char-name '|Psi| (integer->char #x003A8))
; Ω	Greek Capital Letter Omega
(char-name '|Omega| (integer->char #x003A9))
; α	Greek Small Letter Alpha
(char-name '|alpha| (integer->char #x003B1))
; β	Greek Small Letter Beta
(char-name '|beta| (integer->char #x003B2))
; γ	Greek Small Letter Gamma
(char-name '|gamma| (integer->char #x003B3))
; δ	Greek Small Letter Delta
(char-name '|delta| (integer->char #x003B4))
; ε	Greek Small Letter Epsilon
(char-name '|upepsilon| (integer->char #x003B5))
; ε	Greek Small Letter Epsilon
(char-name '|varepsilon| (integer->char #x003B5))
; ζ	Greek Small Letter Zeta
(char-name '|zeta| (integer->char #x003B6))
; η	Greek Small Letter Eta
(char-name '|eta| (integer->char #x003B7))
; θ	Greek Small Letter Theta
(char-name '|theta| (integer->char #x003B8))
; ι	Greek Small Letter Iota
(char-name '|iota| (integer->char #x003B9))
; κ	Greek Small Letter Kappa
(char-name '|kappa| (integer->char #x003BA))
; λ	Greek Small Letter Lamda / Greek Small Letter Lambda
(char-name '|lambda| (integer->char #x003BB))
; μ	Greek Small Letter Mu
(char-name '|mu| (integer->char #x003BC))
; ν	Greek Small Letter Nu
(char-name '|nu| (integer->char #x003BD))
; ξ	Greek Small Letter Xi
(char-name '|xi| (integer->char #x003BE))
; ο	Greek Small Letter Omicron
(char-name '|upomicron| (integer->char #x003BF))
; π	Greek Small Letter Pi
(char-name '|pi| (integer->char #x003C0))
; ρ	Greek Small Letter Rho
(char-name '|rho| (integer->char #x003C1))
; ς	Greek Small Letter Final Sigma
(char-name '|varsigma| (integer->char #x003C2))
; σ	Greek Small Letter Sigma
(char-name '|sigma| (integer->char #x003C3))
; τ	Greek Small Letter Tau
(char-name '|tau| (integer->char #x003C4))
; υ	Greek Small Letter Upsilon
(char-name '|upsilon| (integer->char #x003C5))
; φ	Greek Small Letter Phi
(char-name '|varphi| (integer->char #x003C6))
; χ	Greek Small Letter Chi
(char-name '|chi| (integer->char #x003C7))
; ψ	Greek Small Letter Psi
(char-name '|psi| (integer->char #x003C8))
; ω	Greek Small Letter Omega
(char-name '|omega| (integer->char #x003C9))
; ϐ	Greek Beta Symbol / Greek Small Letter Curled Beta
(char-name '|upvarbeta| (integer->char #x003D0))
; ϑ	Greek Theta Symbol / Greek Small Letter Script Theta
(char-name '|vartheta| (integer->char #x003D1))
; ϕ	Greek Phi Symbol / Greek Small Letter Script Phi
(char-name '|phi| (integer->char #x003D5))
; ϖ	Greek Pi Symbol / Greek Small Letter Omega Pi
(char-name '|varpi| (integer->char #x003D6))
; Ϙ	Greek Letter Archaic Koppa
(char-name '|upoldKoppa| (integer->char #x003D8))
; ϙ	Greek Small Letter Archaic Koppa
(char-name '|upoldkoppa| (integer->char #x003D9))
; Ϛ	Greek Letter Stigma / Greek Capital Letter Stigma
(char-name '|Stigma| (integer->char #x003DA))
; ϛ	Greek Small Letter Stigma
(char-name '|upstigma| (integer->char #x003DB))
; Ϝ	Greek Letter Digamma / Greek Capital Letter Digamma
(char-name '|Digamma| (integer->char #x003DC))
; ϝ	Greek Small Letter Digamma
(char-name '|digamma| (integer->char #x003DD))
; Ϟ	Greek Letter Koppa / Greek Capital Letter Koppa
(char-name '|Koppa| (integer->char #x003DE))
; ϟ	Greek Small Letter Koppa
(char-name '|upkoppa| (integer->char #x003DF))
; Ϡ	Greek Letter Sampi / Greek Capital Letter Sampi
(char-name '|Sampi| (integer->char #x003E0))
; ϡ	Greek Small Letter Sampi
(char-name '|upsampi| (integer->char #x003E1))
; ϰ	Greek Kappa Symbol / Greek Small Letter Script Kappa
(char-name '|varkappa| (integer->char #x003F0))
; ϱ	Greek Rho Symbol / Greek Small Letter Tailed Rho
(char-name '|varrho| (integer->char #x003F1))
; ϴ	Greek Capital Theta Symbol
(char-name '|varTheta| (integer->char #x003F4))
; ϵ	Greek Lunate Epsilon Symbol
(char-name '|epsilon| (integer->char #x003F5))
; ϶	Greek Reversed Lunate Epsilon Symbol
(char-name '|backepsilon| (integer->char #x003F6))
; ᴬ	Modifier Letter Capital A
(char-name '|^A| (integer->char #x01D2C))
; ᴮ	Modifier Letter Capital B
(char-name '|^B| (integer->char #x01D2E))
; ᴰ	Modifier Letter Capital D
(char-name '|^D| (integer->char #x01D30))
; ᴱ	Modifier Letter Capital E
(char-name '|^E| (integer->char #x01D31))
; ᴳ	Modifier Letter Capital G
(char-name '|^G| (integer->char #x01D33))
; ᴴ	Modifier Letter Capital H
(char-name '|^H| (integer->char #x01D34))
; ᴵ	Modifier Letter Capital I
(char-name '|^I| (integer->char #x01D35))
; ᴶ	Modifier Letter Capital J
(char-name '|^J| (integer->char #x01D36))
; ᴷ	Modifier Letter Capital K
(char-name '|^K| (integer->char #x01D37))
; ᴸ	Modifier Letter Capital L
(char-name '|^L| (integer->char #x01D38))
; ᴹ	Modifier Letter Capital M
(char-name '|^M| (integer->char #x01D39))
; ᴺ	Modifier Letter Capital N
(char-name '|^N| (integer->char #x01D3A))
; ᴼ	Modifier Letter Capital O
(char-name '|^O| (integer->char #x01D3C))
; ᴾ	Modifier Letter Capital P
(char-name '|^P| (integer->char #x01D3E))
; ᴿ	Modifier Letter Capital R
(char-name '|^R| (integer->char #x01D3F))
; ᵀ	Modifier Letter Capital T
(char-name '|^T| (integer->char #x01D40))
; ᵁ	Modifier Letter Capital U
(char-name '|^U| (integer->char #x01D41))
; ᵂ	Modifier Letter Capital W
(char-name '|^W| (integer->char #x01D42))
; ᵃ	Modifier Letter Small A
(char-name '|^a| (integer->char #x01D43))
; ᵅ	Modifier Letter Small Alpha
(char-name '|^alpha| (integer->char #x01D45))
; ᵇ	Modifier Letter Small B
(char-name '|^b| (integer->char #x01D47))
; ᵈ	Modifier Letter Small D
(char-name '|^d| (integer->char #x01D48))
; ᵉ	Modifier Letter Small E
(char-name '|^e| (integer->char #x01D49))
; ᵋ	Modifier Letter Small Open E
(char-name '|^epsilon| (integer->char #x01D4B))
; ᵍ	Modifier Letter Small G
(char-name '|^g| (integer->char #x01D4D))
; ᵏ	Modifier Letter Small K
(char-name '|^k| (integer->char #x01D4F))
; ᵐ	Modifier Letter Small M
(char-name '|^m| (integer->char #x01D50))
; ᵒ	Modifier Letter Small O
(char-name '|^o| (integer->char #x01D52))
; ᵖ	Modifier Letter Small P
(char-name '|^p| (integer->char #x01D56))
; ᵗ	Modifier Letter Small T
(char-name '|^t| (integer->char #x01D57))
; ᵘ	Modifier Letter Small U
(char-name '|^u| (integer->char #x01D58))
; ᵛ	Modifier Letter Small V
(char-name '|^v| (integer->char #x01D5B))
; ᵝ	Modifier Letter Small Beta
(char-name '|^beta| (integer->char #x01D5D))
; ᵞ	Modifier Letter Small Greek Gamma
(char-name '|^gamma| (integer->char #x01D5E))
; ᵟ	Modifier Letter Small Delta
(char-name '|^delta| (integer->char #x01D5F))
; ᵠ	Modifier Letter Small Greek Phi
(char-name '|^phi| (integer->char #x01D60))
; ᵡ	Modifier Letter Small Chi
(char-name '|^chi| (integer->char #x01D61))
; ᵢ	Latin Subscript Small Letter I
(char-name '|_i| (integer->char #x01D62))
; ᵣ	Latin Subscript Small Letter R
(char-name '|_r| (integer->char #x01D63))
; ᵤ	Latin Subscript Small Letter U
(char-name '|_u| (integer->char #x01D64))
; ᵥ	Latin Subscript Small Letter V
(char-name '|_v| (integer->char #x01D65))
; ᵦ	Greek Subscript Small Letter Beta
(char-name '|_beta| (integer->char #x01D66))
; ᵧ	Greek Subscript Small Letter Gamma
(char-name '|_gamma| (integer->char #x01D67))
; ᵨ	Greek Subscript Small Letter Rho
(char-name '|_rho| (integer->char #x01D68))
; ᵩ	Greek Subscript Small Letter Phi
(char-name '|_phi| (integer->char #x01D69))
; ᵪ	Greek Subscript Small Letter Chi
(char-name '|_chi| (integer->char #x01D6A))
; ᶜ	Modifier Letter Small C
(char-name '|^c| (integer->char #x01D9C))
; ᶠ	Modifier Letter Small F
(char-name '|^f| (integer->char #x01DA0))
; ᶥ	Modifier Letter Small Iota
(char-name '|^iota| (integer->char #x01DA5))
; ᶲ	Modifier Letter Small Phi
(char-name '|^Phi| (integer->char #x01DB2))
; ᶻ	Modifier Letter Small Z
(char-name '|^z| (integer->char #x01DBB))
; ᶿ	Modifier Letter Small Theta
(char-name '|^theta| (integer->char #x01DBF))
; 	En Space
(char-name '|enspace| (integer->char #x02002))
; 	Em Space
(char-name '|quad| (integer->char #x02003))
; 	Four-Per-Em Space
(char-name '|thickspace| (integer->char #x02005))
; 	Thin Space
(char-name '|thinspace| (integer->char #x02009))
; 	Hair Space
(char-name '|hspace| (integer->char #x0200A))
; –	En Dash
(char-name '|endash| (integer->char #x02013))
; —	Em Dash
(char-name '|emdash| (integer->char #x02014))
; ‖	Double Vertical Line / Double Vertical Bar
(char-name '|Vert| (integer->char #x02016))
; ‘	Left Single Quotation Mark / Single Turned Comma Quotation Mark
(char-name '|lq| (integer->char #x02018))
; ’	Right Single Quotation Mark / Single Comma Quotation Mark
(char-name '|rq| (integer->char #x02019))
; ‛	Single High-Reversed-9 Quotation Mark / Single Reversed Comma Quotation Mark
(char-name '|reapos| (integer->char #x0201B))
; “	Left Double Quotation Mark / Double Turned Comma Quotation Mark
(char-name '|quotedblleft| (integer->char #x0201C))
; ”	Right Double Quotation Mark / Double Comma Quotation Mark
(char-name '|quotedblright| (integer->char #x0201D))
; †	Dagger
(char-name '|dagger| (integer->char #x02020))
; ‡	Double Dagger
(char-name '|ddagger| (integer->char #x02021))
; •	Bullet
(char-name '|bullet| (integer->char #x02022))
; …	Horizontal Ellipsis
(char-name '|dots| (integer->char #x02026))
; …	Horizontal Ellipsis
(char-name '|ldots| (integer->char #x02026))
; ‰	Per Mille Sign
(char-name '|perthousand| (integer->char #x02030))
; ‱	Per Ten Thousand Sign
(char-name '|pertenthousand| (integer->char #x02031))
; ′	Prime
(char-name '|prime| (integer->char #x02032))
; ″	Double Prime
(char-name '|pprime| (integer->char #x02033))
; ‴	Triple Prime
(char-name '|ppprime| (integer->char #x02034))
; ‵	Reversed Prime
(char-name '|backprime| (integer->char #x02035))
; ‶	Reversed Double Prime
(char-name '|backpprime| (integer->char #x02036))
; ‷	Reversed Triple Prime
(char-name '|backppprime| (integer->char #x02037))
; ‹	Single Left-Pointing Angle Quotation Mark / Left Pointing Single Guillemet
(char-name '|guilsinglleft| (integer->char #x02039))
; ›	Single Right-Pointing Angle Quotation Mark / Right Pointing Single Guillemet
(char-name '|guilsinglright| (integer->char #x0203A))
; ‼	Double Exclamation Mark
(char-name '|:bangbang:| (integer->char #x0203C))
; ⁀	Character Tie
(char-name '|tieconcat| (integer->char #x02040))
; ⁉	Exclamation Question Mark
(char-name '|:interrobang:| (integer->char #x02049))
; ⁗	Quadruple Prime
(char-name '|pppprime| (integer->char #x02057))
; ⁝	Tricolon
(char-name '|tricolon| (integer->char #x0205D))
; ⁠	Word Joiner
(char-name '|nolinebreak| (integer->char #x02060))
; ⁰	Superscript Zero / Superscript Digit Zero
(char-name '|^0| (integer->char #x02070))
; ⁱ	Superscript Latin Small Letter I
(char-name '|^i| (integer->char #x02071))
; ⁴	Superscript Four / Superscript Digit Four
(char-name '|^4| (integer->char #x02074))
; ⁵	Superscript Five / Superscript Digit Five
(char-name '|^5| (integer->char #x02075))
; ⁶	Superscript Six / Superscript Digit Six
(char-name '|^6| (integer->char #x02076))
; ⁷	Superscript Seven / Superscript Digit Seven
(char-name '|^7| (integer->char #x02077))
; ⁸	Superscript Eight / Superscript Digit Eight
(char-name '|^8| (integer->char #x02078))
; ⁹	Superscript Nine / Superscript Digit Nine
(char-name '|^9| (integer->char #x02079))
; ⁺	Superscript Plus Sign
(char-name '|^+| (integer->char #x0207A))
; ⁻	Superscript Minus / Superscript Hyphen-Minus
(char-name '|^-| (integer->char #x0207B))
; ⁼	Superscript Equals Sign
(char-name '|^=| (integer->char #x0207C))
; ⁽	Superscript Left Parenthesis / Superscript Opening Parenthesis
(char-name '|^(| (integer->char #x0207D))
; ⁾	Superscript Right Parenthesis / Superscript Closing Parenthesis
(char-name '|^)| (integer->char #x0207E))
; ⁿ	Superscript Latin Small Letter N
(char-name '|^n| (integer->char #x0207F))
; ₀	Subscript Zero / Subscript Digit Zero
(char-name '|_0| (integer->char #x02080))
; ₁	Subscript One / Subscript Digit One
(char-name '|_1| (integer->char #x02081))
; ₂	Subscript Two / Subscript Digit Two
(char-name '|_2| (integer->char #x02082))
; ₃	Subscript Three / Subscript Digit Three
(char-name '|_3| (integer->char #x02083))
; ₄	Subscript Four / Subscript Digit Four
(char-name '|_4| (integer->char #x02084))
; ₅	Subscript Five / Subscript Digit Five
(char-name '|_5| (integer->char #x02085))
; ₆	Subscript Six / Subscript Digit Six
(char-name '|_6| (integer->char #x02086))
; ₇	Subscript Seven / Subscript Digit Seven
(char-name '|_7| (integer->char #x02087))
; ₈	Subscript Eight / Subscript Digit Eight
(char-name '|_8| (integer->char #x02088))
; ₉	Subscript Nine / Subscript Digit Nine
(char-name '|_9| (integer->char #x02089))
; ₊	Subscript Plus Sign
(char-name '|_+| (integer->char #x0208A))
; ₋	Subscript Minus / Subscript Hyphen-Minus
(char-name '|_-| (integer->char #x0208B))
; ₌	Subscript Equals Sign
(char-name '|_=| (integer->char #x0208C))
; ₍	Subscript Left Parenthesis / Subscript Opening Parenthesis
(char-name '|_(| (integer->char #x0208D))
; ₎	Subscript Right Parenthesis / Subscript Closing Parenthesis
(char-name '|_)| (integer->char #x0208E))
; ₐ	Latin Subscript Small Letter A
(char-name '|_a| (integer->char #x02090))
; ₑ	Latin Subscript Small Letter E
(char-name '|_e| (integer->char #x02091))
; ₒ	Latin Subscript Small Letter O
(char-name '|_o| (integer->char #x02092))
; ₓ	Latin Subscript Small Letter X
(char-name '|_x| (integer->char #x02093))
; ₔ	Latin Subscript Small Letter Schwa
(char-name '|_schwa| (integer->char #x02094))
; ₕ	Latin Subscript Small Letter H
(char-name '|_h| (integer->char #x02095))
; ₖ	Latin Subscript Small Letter K
(char-name '|_k| (integer->char #x02096))
; ₗ	Latin Subscript Small Letter L
(char-name '|_l| (integer->char #x02097))
; ₘ	Latin Subscript Small Letter M
(char-name '|_m| (integer->char #x02098))
; ₙ	Latin Subscript Small Letter N
(char-name '|_n| (integer->char #x02099))
; ₚ	Latin Subscript Small Letter P
(char-name '|_p| (integer->char #x0209A))
; ₛ	Latin Subscript Small Letter S
(char-name '|_s| (integer->char #x0209B))
; ₜ	Latin Subscript Small Letter T
(char-name '|_t| (integer->char #x0209C))
; ₧	Peseta Sign
(char-name '|pes| (integer->char #x020A7))
; €	Euro Sign
(char-name '|euro| (integer->char #x020AC))
; ⃐	Combining Left Harpoon Above / Non-Spacing Left Harpoon Above
(char-name '|leftharpoonaccent| (integer->char #x020D0))
; ⃑	Combining Right Harpoon Above / Non-Spacing Right Harpoon Above
(char-name '|rightharpoonaccent| (integer->char #x020D1))
; ⃒	Combining Long Vertical Line Overlay / Non-Spacing Long Vertical Bar Overlay
(char-name '|vertoverlay| (integer->char #x020D2))
; ⃖	Combining Left Arrow Above / Non-Spacing Left Arrow Above
(char-name '|overleftarrow| (integer->char #x020D6))
; ⃗	Combining Right Arrow Above / Non-Spacing Right Arrow Above
(char-name '|vec| (integer->char #x020D7))
; ⃛	Combining Three Dots Above / Non-Spacing Three Dots Above
(char-name '|dddot| (integer->char #x020DB))
; ⃜	Combining Four Dots Above / Non-Spacing Four Dots Above
(char-name '|ddddot| (integer->char #x020DC))
; ⃝	Combining Enclosing Circle / Enclosing Circle
(char-name '|enclosecircle| (integer->char #x020DD))
; ⃞	Combining Enclosing Square / Enclosing Square
(char-name '|enclosesquare| (integer->char #x020DE))
; ⃟	Combining Enclosing Diamond / Enclosing Diamond
(char-name '|enclosediamond| (integer->char #x020DF))
; ⃡	Combining Left Right Arrow Above / Non-Spacing Left Right Arrow Above
(char-name '|overleftrightarrow| (integer->char #x020E1))
; ⃤	Combining Enclosing Upward Pointing Triangle
(char-name '|enclosetriangle| (integer->char #x020E4))
; ⃧	Combining Annuity Symbol
(char-name '|annuity| (integer->char #x020E7))
; ⃨	Combining Triple Underdot
(char-name '|threeunderdot| (integer->char #x020E8))
; ⃩	Combining Wide Bridge Above
(char-name '|widebridgeabove| (integer->char #x020E9))
; ⃬	Combining Rightwards Harpoon With Barb Downwards
(char-name '|underrightharpoondown| (integer->char #x020EC))
; ⃭	Combining Leftwards Harpoon With Barb Downwards
(char-name '|underleftharpoondown| (integer->char #x020ED))
; ⃮	Combining Left Arrow Below
(char-name '|underleftarrow| (integer->char #x020EE))
; ⃯	Combining Right Arrow Below
(char-name '|underrightarrow| (integer->char #x020EF))
; ⃰	Combining Asterisk Above
(char-name '|asteraccent| (integer->char #x020F0))
; ℂ	Double-Struck Capital C / Double-Struck C
(char-name '|bbC| (integer->char #x02102))
; ℇ	Euler Constant / Eulers
(char-name '|eulermascheroni| (integer->char #x02107))
; ℊ	Script Small G
(char-name '|scrg| (integer->char #x0210A))
; ℋ	Script Capital H / Script H
(char-name '|scrH| (integer->char #x0210B))
; ℌ	Black-Letter Capital H / Black-Letter H
(char-name '|frakH| (integer->char #x0210C))
; ℍ	Double-Struck Capital H / Double-Struck H
(char-name '|bbH| (integer->char #x0210D))
; ℎ	Planck Constant
(char-name '|planck| (integer->char #x0210E))
; ℏ	Planck Constant Over Two Pi / Planck Constant Over 2 Pi
(char-name '|hslash| (integer->char #x0210F))
; ℐ	Script Capital I / Script I
(char-name '|scrI| (integer->char #x02110))
; ℑ	Black-Letter Capital I / Black-Letter I
(char-name '|Im| (integer->char #x02111))
; ℒ	Script Capital L / Script L
(char-name '|scrL| (integer->char #x02112))
; ℓ	Script Small L
(char-name '|ell| (integer->char #x02113))
; ℕ	Double-Struck Capital N / Double-Struck N
(char-name '|bbN| (integer->char #x02115))
; №	Numero Sign / Numero
(char-name '|numero| (integer->char #x02116))
; ℘	Script Capital P / Script P
(char-name '|wp| (integer->char #x02118))
; ℙ	Double-Struck Capital P / Double-Struck P
(char-name '|bbP| (integer->char #x02119))
; ℚ	Double-Struck Capital Q / Double-Struck Q
(char-name '|bbQ| (integer->char #x0211A))
; ℛ	Script Capital R / Script R
(char-name '|scrR| (integer->char #x0211B))
; ℜ	Black-Letter Capital R / Black-Letter R
(char-name '|Re| (integer->char #x0211C))
; ℝ	Double-Struck Capital R / Double-Struck R
(char-name '|bbR| (integer->char #x0211D))
; ℞	Prescription Take
(char-name '|xrat| (integer->char #x0211E))
; ™	Trade Mark Sign / Trademark
(char-name '|trademark| (integer->char #x02122))
; ™	Trade Mark Sign / Trademark
(char-name '|:tm:| (integer->char #x02122))
; ℤ	Double-Struck Capital Z / Double-Struck Z
(char-name '|bbZ| (integer->char #x02124))
; Ω	Ohm Sign / Ohm
(char-name '|ohm| (integer->char #x02126))
; ℧	Inverted Ohm Sign / Mho
(char-name '|mho| (integer->char #x02127))
; ℨ	Black-Letter Capital Z / Black-Letter Z
(char-name '|frakZ| (integer->char #x02128))
; ℩	Turned Greek Small Letter Iota
(char-name '|turnediota| (integer->char #x02129))
; Å	Angstrom Sign / Angstrom Unit
(char-name '|Angstrom| (integer->char #x0212B))
; ℬ	Script Capital B / Script B
(char-name '|scrB| (integer->char #x0212C))
; ℭ	Black-Letter Capital C / Black-Letter C
(char-name '|frakC| (integer->char #x0212D))
; ℯ	Script Small E
(char-name '|scre| (integer->char #x0212F))
; ℯ	Script Small E
(char-name '|euler| (integer->char #x0212F))
; ℰ	Script Capital E / Script E
(char-name '|scrE| (integer->char #x02130))
; ℱ	Script Capital F / Script F
(char-name '|scrF| (integer->char #x02131))
; Ⅎ	Turned Capital F / Turned F
(char-name '|Finv| (integer->char #x02132))
; ℳ	Script Capital M / Script M
(char-name '|scrM| (integer->char #x02133))
; ℴ	Script Small O
(char-name '|scro| (integer->char #x02134))
; ℵ	Alef Symbol / First Transfinite Cardinal
(char-name '|aleph| (integer->char #x02135))
; ℶ	Bet Symbol / Second Transfinite Cardinal
(char-name '|beth| (integer->char #x02136))
; ℷ	Gimel Symbol / Third Transfinite Cardinal
(char-name '|gimel| (integer->char #x02137))
; ℸ	Dalet Symbol / Fourth Transfinite Cardinal
(char-name '|daleth| (integer->char #x02138))
; ℹ	Information Source
(char-name '|:information_source:| (integer->char #x02139))
; ℼ	Double-Struck Small Pi
(char-name '|bbpi| (integer->char #x0213C))
; ℽ	Double-Struck Small Gamma
(char-name '|bbgamma| (integer->char #x0213D))
; ℾ	Double-Struck Capital Gamma
(char-name '|bbGamma| (integer->char #x0213E))
; ℿ	Double-Struck Capital Pi
(char-name '|bbPi| (integer->char #x0213F))
; ⅀	Double-Struck N-Ary Summation
(char-name '|bbsum| (integer->char #x02140))
; ⅁	Turned Sans-Serif Capital G
(char-name '|Game| (integer->char #x02141))
; ⅂	Turned Sans-Serif Capital L
(char-name '|sansLturned| (integer->char #x02142))
; ⅃	Reversed Sans-Serif Capital L
(char-name '|sansLmirrored| (integer->char #x02143))
; ⅄	Turned Sans-Serif Capital Y
(char-name '|Yup| (integer->char #x02144))
; ⅅ	Double-Struck Italic Capital D
(char-name '|bbiD| (integer->char #x02145))
; ⅆ	Double-Struck Italic Small D
(char-name '|bbid| (integer->char #x02146))
; ⅇ	Double-Struck Italic Small E
(char-name '|bbie| (integer->char #x02147))
; ⅈ	Double-Struck Italic Small I
(char-name '|bbii| (integer->char #x02148))
; ⅉ	Double-Struck Italic Small J
(char-name '|bbij| (integer->char #x02149))
; ⅊	Property Line
(char-name '|PropertyLine| (integer->char #x0214A))
; ⅋	Turned Ampersand
(char-name '|upand| (integer->char #x0214B))
; ⅐	Vulgar Fraction One Seventh
(char-name '|1/7| (integer->char #x02150))
; ⅑	Vulgar Fraction One Ninth
(char-name '|1/9| (integer->char #x02151))
; ⅒	Vulgar Fraction One Tenth
(char-name '|1/10| (integer->char #x02152))
; ⅓	Vulgar Fraction One Third / Fraction One Third
(char-name '|1/3| (integer->char #x02153))
; ⅔	Vulgar Fraction Two Thirds / Fraction Two Thirds
(char-name '|2/3| (integer->char #x02154))
; ⅕	Vulgar Fraction One Fifth / Fraction One Fifth
(char-name '|1/5| (integer->char #x02155))
; ⅖	Vulgar Fraction Two Fifths / Fraction Two Fifths
(char-name '|2/5| (integer->char #x02156))
; ⅗	Vulgar Fraction Three Fifths / Fraction Three Fifths
(char-name '|3/5| (integer->char #x02157))
; ⅘	Vulgar Fraction Four Fifths / Fraction Four Fifths
(char-name '|4/5| (integer->char #x02158))
; ⅙	Vulgar Fraction One Sixth / Fraction One Sixth
(char-name '|1/6| (integer->char #x02159))
; ⅚	Vulgar Fraction Five Sixths / Fraction Five Sixths
(char-name '|5/6| (integer->char #x0215A))
; ⅛	Vulgar Fraction One Eighth / Fraction One Eighth
(char-name '|1/8| (integer->char #x0215B))
; ⅜	Vulgar Fraction Three Eighths / Fraction Three Eighths
(char-name '|3/8| (integer->char #x0215C))
; ⅝	Vulgar Fraction Five Eighths / Fraction Five Eighths
(char-name '|5/8| (integer->char #x0215D))
; ⅞	Vulgar Fraction Seven Eighths / Fraction Seven Eighths
(char-name '|7/8| (integer->char #x0215E))
; ⅟	Fraction Numerator One
(char-name '|1/| (integer->char #x0215F))
; ↉	Vulgar Fraction Zero Thirds
(char-name '|0/3| (integer->char #x02189))
; ←	Leftwards Arrow / Left Arrow
(char-name '|leftarrow| (integer->char #x02190))
; ↑	Upwards Arrow / Up Arrow
(char-name '|uparrow| (integer->char #x02191))
; →	Rightwards Arrow / Right Arrow
(char-name '|to| (integer->char #x02192))
; →	Rightwards Arrow / Right Arrow
(char-name '|rightarrow| (integer->char #x02192))
; ↓	Downwards Arrow / Down Arrow
(char-name '|downarrow| (integer->char #x02193))
; ↔	Left Right Arrow
(char-name '|leftrightarrow| (integer->char #x02194))
; ↔	Left Right Arrow
(char-name '|:left_right_arrow:| (integer->char #x02194))
; ↕	Up Down Arrow
(char-name '|updownarrow| (integer->char #x02195))
; ↕	Up Down Arrow
(char-name '|:arrow_up_down:| (integer->char #x02195))
; ↖	North West Arrow / Upper Left Arrow
(char-name '|nwarrow| (integer->char #x02196))
; ↖	North West Arrow / Upper Left Arrow
(char-name '|:arrow_upper_left:| (integer->char #x02196))
; ↗	North East Arrow / Upper Right Arrow
(char-name '|nearrow| (integer->char #x02197))
; ↗	North East Arrow / Upper Right Arrow
(char-name '|:arrow_upper_right:| (integer->char #x02197))
; ↘	South East Arrow / Lower Right Arrow
(char-name '|searrow| (integer->char #x02198))
; ↘	South East Arrow / Lower Right Arrow
(char-name '|:arrow_lower_right:| (integer->char #x02198))
; ↙	South West Arrow / Lower Left Arrow
(char-name '|swarrow| (integer->char #x02199))
; ↙	South West Arrow / Lower Left Arrow
(char-name '|:arrow_lower_left:| (integer->char #x02199))
; ↚	Leftwards Arrow With Stroke / Left Arrow With Stroke
(char-name '|nleftarrow| (integer->char #x0219A))
; ↛	Rightwards Arrow With Stroke / Right Arrow With Stroke
(char-name '|nrightarrow| (integer->char #x0219B))
; ↜	Leftwards Wave Arrow / Left Wave Arrow
(char-name '|leftwavearrow| (integer->char #x0219C))
; ↝	Rightwards Wave Arrow / Right Wave Arrow
(char-name '|rightwavearrow| (integer->char #x0219D))
; ↞	Leftwards Two Headed Arrow / Left Two Headed Arrow
(char-name '|twoheadleftarrow| (integer->char #x0219E))
; ↟	Upwards Two Headed Arrow / Up Two Headed Arrow
(char-name '|twoheaduparrow| (integer->char #x0219F))
; ↠	Rightwards Two Headed Arrow / Right Two Headed Arrow
(char-name '|twoheadrightarrow| (integer->char #x021A0))
; ↡	Downwards Two Headed Arrow / Down Two Headed Arrow
(char-name '|twoheaddownarrow| (integer->char #x021A1))
; ↢	Leftwards Arrow With Tail / Left Arrow With Tail
(char-name '|leftarrowtail| (integer->char #x021A2))
; ↣	Rightwards Arrow With Tail / Right Arrow With Tail
(char-name '|rightarrowtail| (integer->char #x021A3))
; ↤	Leftwards Arrow From Bar / Left Arrow From Bar
(char-name '|mapsfrom| (integer->char #x021A4))
; ↥	Upwards Arrow From Bar / Up Arrow From Bar
(char-name '|mapsup| (integer->char #x021A5))
; ↦	Rightwards Arrow From Bar / Right Arrow From Bar
(char-name '|mapsto| (integer->char #x021A6))
; ↧	Downwards Arrow From Bar / Down Arrow From Bar
(char-name '|mapsdown| (integer->char #x021A7))
; ↨	Up Down Arrow With Base
(char-name '|updownarrowbar| (integer->char #x021A8))
; ↩	Leftwards Arrow With Hook / Left Arrow With Hook
(char-name '|hookleftarrow| (integer->char #x021A9))
; ↩	Leftwards Arrow With Hook / Left Arrow With Hook
(char-name '|:leftwards_arrow_with_hook:| (integer->char #x021A9))
; ↪	Rightwards Arrow With Hook / Right Arrow With Hook
(char-name '|hookrightarrow| (integer->char #x021AA))
; ↪	Rightwards Arrow With Hook / Right Arrow With Hook
(char-name '|:arrow_right_hook:| (integer->char #x021AA))
; ↫	Leftwards Arrow With Loop / Left Arrow With Loop
(char-name '|looparrowleft| (integer->char #x021AB))
; ↬	Rightwards Arrow With Loop / Right Arrow With Loop
(char-name '|looparrowright| (integer->char #x021AC))
; ↭	Left Right Wave Arrow
(char-name '|leftrightsquigarrow| (integer->char #x021AD))
; ↮	Left Right Arrow With Stroke
(char-name '|nleftrightarrow| (integer->char #x021AE))
; ↯	Downwards Zigzag Arrow / Down Zigzag Arrow
(char-name '|downzigzagarrow| (integer->char #x021AF))
; ↰	Upwards Arrow With Tip Leftwards / Up Arrow With Tip Left
(char-name '|Lsh| (integer->char #x021B0))
; ↱	Upwards Arrow With Tip Rightwards / Up Arrow With Tip Right
(char-name '|Rsh| (integer->char #x021B1))
; ↲	Downwards Arrow With Tip Leftwards / Down Arrow With Tip Left
(char-name '|Ldsh| (integer->char #x021B2))
; ↳	Downwards Arrow With Tip Rightwards / Down Arrow With Tip Right
(char-name '|Rdsh| (integer->char #x021B3))
; ↴	Rightwards Arrow With Corner Downwards / Right Arrow With Corner Down
(char-name '|linefeed| (integer->char #x021B4))
; ↵	Downwards Arrow With Corner Leftwards / Down Arrow With Corner Left
(char-name '|carriagereturn| (integer->char #x021B5))
; ↶	Anticlockwise Top Semicircle Arrow
(char-name '|curvearrowleft| (integer->char #x021B6))
; ↷	Clockwise Top Semicircle Arrow
(char-name '|curvearrowright| (integer->char #x021B7))
; ↸	North West Arrow To Long Bar / Upper Left Arrow To Long Bar
(char-name '|barovernorthwestarrow| (integer->char #x021B8))
; ↹	Leftwards Arrow To Bar Over Rightwards Arrow To Bar / Left Arrow To Bar Over Right Arrow To Bar
(char-name '|barleftarrowrightarrowbar| (integer->char #x021B9))
; ↺	Anticlockwise Open Circle Arrow
(char-name '|circlearrowleft| (integer->char #x021BA))
; ↻	Clockwise Open Circle Arrow
(char-name '|circlearrowright| (integer->char #x021BB))
; ↼	Leftwards Harpoon With Barb Upwards / Left Harpoon With Barb Up
(char-name '|leftharpoonup| (integer->char #x021BC))
; ↽	Leftwards Harpoon With Barb Downwards / Left Harpoon With Barb Down
(char-name '|leftharpoondown| (integer->char #x021BD))
; ↾	Upwards Harpoon With Barb Rightwards / Up Harpoon With Barb Right
(char-name '|upharpoonright| (integer->char #x021BE))
; ↿	Upwards Harpoon With Barb Leftwards / Up Harpoon With Barb Left
(char-name '|upharpoonleft| (integer->char #x021BF))
; ⇀	Rightwards Harpoon With Barb Upwards / Right Harpoon With Barb Up
(char-name '|rightharpoonup| (integer->char #x021C0))
; ⇁	Rightwards Harpoon With Barb Downwards / Right Harpoon With Barb Down
(char-name '|rightharpoondown| (integer->char #x021C1))
; ⇂	Downwards Harpoon With Barb Rightwards / Down Harpoon With Barb Right
(char-name '|downharpoonright| (integer->char #x021C2))
; ⇃	Downwards Harpoon With Barb Leftwards / Down Harpoon With Barb Left
(char-name '|downharpoonleft| (integer->char #x021C3))
; ⇄	Rightwards Arrow Over Leftwards Arrow / Right Arrow Over Left Arrow
(char-name '|rightleftarrows| (integer->char #x021C4))
; ⇅	Upwards Arrow Leftwards Of Downwards Arrow / Up Arrow Left Of Down Arrow
(char-name '|dblarrowupdown| (integer->char #x021C5))
; ⇆	Leftwards Arrow Over Rightwards Arrow / Left Arrow Over Right Arrow
(char-name '|leftrightarrows| (integer->char #x021C6))
; ⇇	Leftwards Paired Arrows / Left Paired Arrows
(char-name '|leftleftarrows| (integer->char #x021C7))
; ⇈	Upwards Paired Arrows / Up Paired Arrows
(char-name '|upuparrows| (integer->char #x021C8))
; ⇉	Rightwards Paired Arrows / Right Paired Arrows
(char-name '|rightrightarrows| (integer->char #x021C9))
; ⇊	Downwards Paired Arrows / Down Paired Arrows
(char-name '|downdownarrows| (integer->char #x021CA))
; ⇋	Leftwards Harpoon Over Rightwards Harpoon / Left Harpoon Over Right Harpoon
(char-name '|leftrightharpoons| (integer->char #x021CB))
; ⇌	Rightwards Harpoon Over Leftwards Harpoon / Right Harpoon Over Left Harpoon
(char-name '|rightleftharpoons| (integer->char #x021CC))
; ⇍	Leftwards Double Arrow With Stroke / Left Double Arrow With Stroke
(char-name '|nLeftarrow| (integer->char #x021CD))
; ⇎	Left Right Double Arrow With Stroke
(char-name '|nLeftrightarrow| (integer->char #x021CE))
; ⇏	Rightwards Double Arrow With Stroke / Right Double Arrow With Stroke
(char-name '|nRightarrow| (integer->char #x021CF))
; ⇐	Leftwards Double Arrow / Left Double Arrow
(char-name '|Leftarrow| (integer->char #x021D0))
; ⇑	Upwards Double Arrow / Up Double Arrow
(char-name '|Uparrow| (integer->char #x021D1))
; ⇒	Rightwards Double Arrow / Right Double Arrow
(char-name '|Rightarrow| (integer->char #x021D2))
; ⇓	Downwards Double Arrow / Down Double Arrow
(char-name '|Downarrow| (integer->char #x021D3))
; ⇔	Left Right Double Arrow
(char-name '|Leftrightarrow| (integer->char #x021D4))
; ⇕	Up Down Double Arrow
(char-name '|Updownarrow| (integer->char #x021D5))
; ⇖	North West Double Arrow / Upper Left Double Arrow
(char-name '|Nwarrow| (integer->char #x021D6))
; ⇗	North East Double Arrow / Upper Right Double Arrow
(char-name '|Nearrow| (integer->char #x021D7))
; ⇘	South East Double Arrow / Lower Right Double Arrow
(char-name '|Searrow| (integer->char #x021D8))
; ⇙	South West Double Arrow / Lower Left Double Arrow
(char-name '|Swarrow| (integer->char #x021D9))
; ⇚	Leftwards Triple Arrow / Left Triple Arrow
(char-name '|Lleftarrow| (integer->char #x021DA))
; ⇛	Rightwards Triple Arrow / Right Triple Arrow
(char-name '|Rrightarrow| (integer->char #x021DB))
; ⇜	Leftwards Squiggle Arrow / Left Squiggle Arrow
(char-name '|leftsquigarrow| (integer->char #x021DC))
; ⇝	Rightwards Squiggle Arrow / Right Squiggle Arrow
(char-name '|rightsquigarrow| (integer->char #x021DD))
; ⇞	Upwards Arrow With Double Stroke / Up Arrow With Double Stroke
(char-name '|nHuparrow| (integer->char #x021DE))
; ⇟	Downwards Arrow With Double Stroke / Down Arrow With Double Stroke
(char-name '|nHdownarrow| (integer->char #x021DF))
; ⇠	Leftwards Dashed Arrow / Left Dashed Arrow
(char-name '|leftdasharrow| (integer->char #x021E0))
; ⇡	Upwards Dashed Arrow / Up Dashed Arrow
(char-name '|updasharrow| (integer->char #x021E1))
; ⇢	Rightwards Dashed Arrow / Right Dashed Arrow
(char-name '|rightdasharrow| (integer->char #x021E2))
; ⇣	Downwards Dashed Arrow / Down Dashed Arrow
(char-name '|downdasharrow| (integer->char #x021E3))
; ⇤	Leftwards Arrow To Bar / Left Arrow To Bar
(char-name '|barleftarrow| (integer->char #x021E4))
; ⇥	Rightwards Arrow To Bar / Right Arrow To Bar
(char-name '|rightarrowbar| (integer->char #x021E5))
; ⇦	Leftwards White Arrow / White Left Arrow
(char-name '|leftwhitearrow| (integer->char #x021E6))
; ⇧	Upwards White Arrow / White Up Arrow
(char-name '|upwhitearrow| (integer->char #x021E7))
; ⇨	Rightwards White Arrow / White Right Arrow
(char-name '|rightwhitearrow| (integer->char #x021E8))
; ⇩	Downwards White Arrow / White Down Arrow
(char-name '|downwhitearrow| (integer->char #x021E9))
; ⇪	Upwards White Arrow From Bar / White Up Arrow From Bar
(char-name '|whitearrowupfrombar| (integer->char #x021EA))
; ⇴	Right Arrow With Small Circle
(char-name '|circleonrightarrow| (integer->char #x021F4))
; ⇵	Downwards Arrow Leftwards Of Upwards Arrow
(char-name '|DownArrowUpArrow| (integer->char #x021F5))
; ⇶	Three Rightwards Arrows
(char-name '|rightthreearrows| (integer->char #x021F6))
; ⇷	Leftwards Arrow With Vertical Stroke
(char-name '|nvleftarrow| (integer->char #x021F7))
; ⇸	Rightwards Arrow With Vertical Stroke
(char-name '|nvrightarrow| (integer->char #x021F8))
; ⇹	Left Right Arrow With Vertical Stroke
(char-name '|nvleftrightarrow| (integer->char #x021F9))
; ⇺	Leftwards Arrow With Double Vertical Stroke
(char-name '|nVleftarrow| (integer->char #x021FA))
; ⇻	Rightwards Arrow With Double Vertical Stroke
(char-name '|nVrightarrow| (integer->char #x021FB))
; ⇼	Left Right Arrow With Double Vertical Stroke
(char-name '|nVleftrightarrow| (integer->char #x021FC))
; ⇽	Leftwards Open-Headed Arrow
(char-name '|leftarrowtriangle| (integer->char #x021FD))
; ⇾	Rightwards Open-Headed Arrow
(char-name '|rightarrowtriangle| (integer->char #x021FE))
; ⇿	Left Right Open-Headed Arrow
(char-name '|leftrightarrowtriangle| (integer->char #x021FF))
; ∀	For All
(char-name '|forall| (integer->char #x02200))
; ∁	Complement
(char-name '|complement| (integer->char #x02201))
; ∂	Partial Differential
(char-name '|partial| (integer->char #x02202))
; ∃	There Exists
(char-name '|exists| (integer->char #x02203))
; ∄	There Does Not Exist
(char-name '|nexists| (integer->char #x02204))
; ∅	Empty Set
(char-name '|varnothing| (integer->char #x02205))
; ∅	Empty Set
(char-name '|emptyset| (integer->char #x02205))
; ∆	Increment
(char-name '|increment| (integer->char #x02206))
; ∇	Nabla
(char-name '|del| (integer->char #x02207))
; ∇	Nabla
(char-name '|nabla| (integer->char #x02207))
; ∈	Element Of
(char-name '|in| (integer->char #x02208))
; ∉	Not An Element Of
(char-name '|notin| (integer->char #x02209))
; ∊	Small Element Of
(char-name '|smallin| (integer->char #x0220A))
; ∋	Contains As Member
(char-name '|ni| (integer->char #x0220B))
; ∌	Does Not Contain As Member
(char-name '|nni| (integer->char #x0220C))
; ∍	Small Contains As Member
(char-name '|smallni| (integer->char #x0220D))
; ∎	End Of Proof
(char-name '|QED| (integer->char #x0220E))
; ∏	N-Ary Product
(char-name '|prod| (integer->char #x0220F))
; ∐	N-Ary Coproduct
(char-name '|coprod| (integer->char #x02210))
; ∑	N-Ary Summation
(char-name '|sum| (integer->char #x02211))
; −	Minus Sign
(char-name '|minus| (integer->char #x02212))
; ∓	Minus-Or-Plus Sign
(char-name '|mp| (integer->char #x02213))
; ∔	Dot Plus
(char-name '|dotplus| (integer->char #x02214))
; ∖	Set Minus
(char-name '|setminus| (integer->char #x02216))
; ∗	Asterisk Operator
(char-name '|ast| (integer->char #x02217))
; ∘	Ring Operator
(char-name '|circ| (integer->char #x02218))
; ∙	Bullet Operator
(char-name '|vysmblkcircle| (integer->char #x02219))
; √	Square Root
(char-name '|surd| (integer->char #x0221A))
; √	Square Root
(char-name '|sqrt| (integer->char #x0221A))
; ∛	Cube Root
(char-name '|cbrt| (integer->char #x0221B))
; ∜	Fourth Root
(char-name '|fourthroot| (integer->char #x0221C))
; ∝	Proportional To
(char-name '|propto| (integer->char #x0221D))
; ∞	Infinity
(char-name '|infty| (integer->char #x0221E))
; ∟	Right Angle
(char-name '|rightangle| (integer->char #x0221F))
; ∠	Angle
(char-name '|angle| (integer->char #x02220))
; ∡	Measured Angle
(char-name '|measuredangle| (integer->char #x02221))
; ∢	Spherical Angle
(char-name '|sphericalangle| (integer->char #x02222))
; ∣	Divides
(char-name '|mid| (integer->char #x02223))
; ∤	Does Not Divide
(char-name '|nmid| (integer->char #x02224))
; ∥	Parallel To
(char-name '|parallel| (integer->char #x02225))
; ∦	Not Parallel To
(char-name '|nparallel| (integer->char #x02226))
; ∧	Logical And
(char-name '|wedge| (integer->char #x02227))
; ∨	Logical Or
(char-name '|vee| (integer->char #x02228))
; ∩	Intersection
(char-name '|cap| (integer->char #x02229))
; ∪	Union
(char-name '|cup| (integer->char #x0222A))
; ∫	Integral
(char-name '|int| (integer->char #x0222B))
; ∬	Double Integral
(char-name '|iint| (integer->char #x0222C))
; ∭	Triple Integral
(char-name '|iiint| (integer->char #x0222D))
; ∮	Contour Integral
(char-name '|oint| (integer->char #x0222E))
; ∯	Surface Integral
(char-name '|oiint| (integer->char #x0222F))
; ∰	Volume Integral
(char-name '|oiiint| (integer->char #x02230))
; ∱	Clockwise Integral
(char-name '|clwintegral| (integer->char #x02231))
; ∲	Clockwise Contour Integral
(char-name '|varointclockwise| (integer->char #x02232))
; ∳	Anticlockwise Contour Integral
(char-name '|ointctrclockwise| (integer->char #x02233))
; ∴	Therefore
(char-name '|therefore| (integer->char #x02234))
; ∵	Because
(char-name '|because| (integer->char #x02235))
; ∷	Proportion
(char-name '|Colon| (integer->char #x02237))
; ∸	Dot Minus
(char-name '|dotminus| (integer->char #x02238))
; ∺	Geometric Proportion
(char-name '|dotsminusdots| (integer->char #x0223A))
; ∻	Homothetic
(char-name '|kernelcontraction| (integer->char #x0223B))
; ∼	Tilde Operator
(char-name '|sim| (integer->char #x0223C))
; ∽	Reversed Tilde
(char-name '|backsim| (integer->char #x0223D))
; ∾	Inverted Lazy S
(char-name '|lazysinv| (integer->char #x0223E))
; ∿	Sine Wave
(char-name '|sinewave| (integer->char #x0223F))
; ≀	Wreath Product
(char-name '|wr| (integer->char #x02240))
; ≁	Not Tilde
(char-name '|nsim| (integer->char #x02241))
; ≂	Minus Tilde
(char-name '|eqsim| (integer->char #x02242))
;(char-name '|neqsim|  U+02242 + U+00338)			; ≂̸	Minus Tilde + Combining Long Solidus Overlay / Non-Spacing Long Slash Overlay
; ≃	Asymptotically Equal To
(char-name '|simeq| (integer->char #x02243))
; ≄	Not Asymptotically Equal To
(char-name '|nsime| (integer->char #x02244))
; ≅	Approximately Equal To
(char-name '|cong| (integer->char #x02245))
; ≆	Approximately But Not Actually Equal To
(char-name '|approxnotequal| (integer->char #x02246))
; ≇	Neither Approximately Nor Actually Equal To
(char-name '|ncong| (integer->char #x02247))
; ≈	Almost Equal To
(char-name '|approx| (integer->char #x02248))
; ≉	Not Almost Equal To
(char-name '|napprox| (integer->char #x02249))
; ≊	Almost Equal Or Equal To
(char-name '|approxeq| (integer->char #x0224A))
; ≋	Triple Tilde
(char-name '|tildetrpl| (integer->char #x0224B))
; ≌	All Equal To
(char-name '|allequal| (integer->char #x0224C))
; ≍	Equivalent To
(char-name '|asymp| (integer->char #x0224D))
; ≎	Geometrically Equivalent To
(char-name '|Bumpeq| (integer->char #x0224E))
;(char-name '|nBumpeq|  U+0224E + U+00338)			; ≎̸	Geometrically Equivalent To + Combining Long Solidus Overlay / Non-Spacing Long Slash Overlay
; ≏	Difference Between
(char-name '|bumpeq| (integer->char #x0224F))
;(char-name '|nbumpeq|  U+0224F + U+00338)			; ≏̸	Difference Between + Combining Long Solidus Overlay / Non-Spacing Long Slash Overlay
; ≐	Approaches The Limit
(char-name '|doteq| (integer->char #x02250))
; ≑	Geometrically Equal To
(char-name '|Doteq| (integer->char #x02251))
; ≒	Approximately Equal To Or The Image Of
(char-name '|fallingdotseq| (integer->char #x02252))
; ≓	Image Of Or Approximately Equal To
(char-name '|risingdotseq| (integer->char #x02253))
; ≔	Colon Equals / Colon Equal
(char-name '|coloneq| (integer->char #x02254))
; ≕	Equals Colon / Equal Colon
(char-name '|eqcolon| (integer->char #x02255))
; ≖	Ring In Equal To
(char-name '|eqcirc| (integer->char #x02256))
; ≗	Ring Equal To
(char-name '|circeq| (integer->char #x02257))
; ≘	Corresponds To
(char-name '|arceq| (integer->char #x02258))
; ≙	Estimates
(char-name '|wedgeq| (integer->char #x02259))
; ≚	Equiangular To
(char-name '|veeeq| (integer->char #x0225A))
; ≛	Star Equals
(char-name '|starequal| (integer->char #x0225B))
; ≜	Delta Equal To
(char-name '|triangleq| (integer->char #x0225C))
; ≝	Equal To By Definition
(char-name '|eqdef| (integer->char #x0225D))
; ≞	Measured By
(char-name '|measeq| (integer->char #x0225E))
; ≟	Questioned Equal To
(char-name '|questeq| (integer->char #x0225F))
; ≠	Not Equal To
(char-name '|ne| (integer->char #x02260))
; ≡	Identical To
(char-name '|equiv| (integer->char #x02261))
; ≢	Not Identical To
(char-name '|nequiv| (integer->char #x02262))
; ≣	Strictly Equivalent To
(char-name '|Equiv| (integer->char #x02263))
; ≤	Less-Than Or Equal To / Less Than Or Equal To
(char-name '|le| (integer->char #x02264))
; ≤	Less-Than Or Equal To / Less Than Or Equal To
(char-name '|leq| (integer->char #x02264))
; ≥	Greater-Than Or Equal To / Greater Than Or Equal To
(char-name '|ge| (integer->char #x02265))
; ≥	Greater-Than Or Equal To / Greater Than Or Equal To
(char-name '|geq| (integer->char #x02265))
; ≦	Less-Than Over Equal To / Less Than Over Equal To
(char-name '|leqq| (integer->char #x02266))
; ≧	Greater-Than Over Equal To / Greater Than Over Equal To
(char-name '|geqq| (integer->char #x02267))
; ≨	Less-Than But Not Equal To / Less Than But Not Equal To
(char-name '|lneqq| (integer->char #x02268))
;(char-name '|lvertneqq|  U+02268 + U+0FE00)			; ≨︀	Less-Than But Not Equal To / Less Than But Not Equal To + Variation Selector-1
; ≩	Greater-Than But Not Equal To / Greater Than But Not Equal To
(char-name '|gneqq| (integer->char #x02269))
;(char-name '|gvertneqq|  U+02269 + U+0FE00)			; ≩︀	Greater-Than But Not Equal To / Greater Than But Not Equal To + Variation Selector-1
; ≪	Much Less-Than / Much Less Than
(char-name '|ll| (integer->char #x0226A))
;(char-name '|NotLessLess|  U+0226A + U+00338)			; ≪̸	Much Less-Than / Much Less Than + Combining Long Solidus Overlay / Non-Spacing Long Slash Overlay
; ≫	Much Greater-Than / Much Greater Than
(char-name '|gg| (integer->char #x0226B))
;(char-name '|NotGreaterGreater|  U+0226B + U+00338)			; ≫̸	Much Greater-Than / Much Greater Than + Combining Long Solidus Overlay / Non-Spacing Long Slash Overlay
; ≬	Between
(char-name '|between| (integer->char #x0226C))
; ≭	Not Equivalent To
(char-name '|nasymp| (integer->char #x0226D))
; ≮	Not Less-Than / Not Less Than
(char-name '|nless| (integer->char #x0226E))
; ≯	Not Greater-Than / Not Greater Than
(char-name '|ngtr| (integer->char #x0226F))
; ≰	Neither Less-Than Nor Equal To / Neither Less Than Nor Equal To
(char-name '|nleq| (integer->char #x02270))
; ≱	Neither Greater-Than Nor Equal To / Neither Greater Than Nor Equal To
(char-name '|ngeq| (integer->char #x02271))
; ≲	Less-Than Or Equivalent To / Less Than Or Equivalent To
(char-name '|lesssim| (integer->char #x02272))
; ≳	Greater-Than Or Equivalent To / Greater Than Or Equivalent To
(char-name '|gtrsim| (integer->char #x02273))
; ≴	Neither Less-Than Nor Equivalent To / Neither Less Than Nor Equivalent To
(char-name '|nlesssim| (integer->char #x02274))
; ≵	Neither Greater-Than Nor Equivalent To / Neither Greater Than Nor Equivalent To
(char-name '|ngtrsim| (integer->char #x02275))
; ≶	Less-Than Or Greater-Than / Less Than Or Greater Than
(char-name '|lessgtr| (integer->char #x02276))
; ≷	Greater-Than Or Less-Than / Greater Than Or Less Than
(char-name '|gtrless| (integer->char #x02277))
; ≸	Neither Less-Than Nor Greater-Than / Neither Less Than Nor Greater Than
(char-name '|notlessgreater| (integer->char #x02278))
; ≹	Neither Greater-Than Nor Less-Than / Neither Greater Than Nor Less Than
(char-name '|notgreaterless| (integer->char #x02279))
; ≺	Precedes
(char-name '|prec| (integer->char #x0227A))
; ≻	Succeeds
(char-name '|succ| (integer->char #x0227B))
; ≼	Precedes Or Equal To
(char-name '|preccurlyeq| (integer->char #x0227C))
; ≽	Succeeds Or Equal To
(char-name '|succcurlyeq| (integer->char #x0227D))
; ≾	Precedes Or Equivalent To
(char-name '|precsim| (integer->char #x0227E))
;(char-name '|nprecsim|  U+0227E + U+00338)			; ≾̸	Precedes Or Equivalent To + Combining Long Solidus Overlay / Non-Spacing Long Slash Overlay
; ≿	Succeeds Or Equivalent To
(char-name '|succsim| (integer->char #x0227F))
;(char-name '|nsuccsim|  U+0227F + U+00338)			; ≿̸	Succeeds Or Equivalent To + Combining Long Solidus Overlay / Non-Spacing Long Slash Overlay
; ⊀	Does Not Precede
(char-name '|nprec| (integer->char #x02280))
; ⊁	Does Not Succeed
(char-name '|nsucc| (integer->char #x02281))
; ⊂	Subset Of
(char-name '|subset| (integer->char #x02282))
; ⊃	Superset Of
(char-name '|supset| (integer->char #x02283))
; ⊄	Not A Subset Of
(char-name '|nsubset| (integer->char #x02284))
; ⊅	Not A Superset Of
(char-name '|nsupset| (integer->char #x02285))
; ⊆	Subset Of Or Equal To
(char-name '|subseteq| (integer->char #x02286))
; ⊇	Superset Of Or Equal To
(char-name '|supseteq| (integer->char #x02287))
; ⊈	Neither A Subset Of Nor Equal To
(char-name '|nsubseteq| (integer->char #x02288))
; ⊉	Neither A Superset Of Nor Equal To
(char-name '|nsupseteq| (integer->char #x02289))
; ⊊	Subset Of With Not Equal To / Subset Of Or Not Equal To
(char-name '|subsetneq| (integer->char #x0228A))
;(char-name '|varsubsetneqq|  U+0228A + U+0FE00)			; ⊊︀	Subset Of With Not Equal To / Subset Of Or Not Equal To + Variation Selector-1
; ⊋	Superset Of With Not Equal To / Superset Of Or Not Equal To
(char-name '|supsetneq| (integer->char #x0228B))
;(char-name '|varsupsetneq|  U+0228B + U+0FE00)			; ⊋︀	Superset Of With Not Equal To / Superset Of Or Not Equal To + Variation Selector-1
; ⊍	Multiset Multiplication
(char-name '|cupdot| (integer->char #x0228D))
; ⊎	Multiset Union
(char-name '|uplus| (integer->char #x0228E))
; ⊏	Square Image Of
(char-name '|sqsubset| (integer->char #x0228F))
;(char-name '|NotSquareSubset|  U+0228F + U+00338)			; ⊏̸	Square Image Of + Combining Long Solidus Overlay / Non-Spacing Long Slash Overlay
; ⊐	Square Original Of
(char-name '|sqsupset| (integer->char #x02290))
;(char-name '|NotSquareSuperset|  U+02290 + U+00338)			; ⊐̸	Square Original Of + Combining Long Solidus Overlay / Non-Spacing Long Slash Overlay
; ⊑	Square Image Of Or Equal To
(char-name '|sqsubseteq| (integer->char #x02291))
; ⊒	Square Original Of Or Equal To
(char-name '|sqsupseteq| (integer->char #x02292))
; ⊓	Square Cap
(char-name '|sqcap| (integer->char #x02293))
; ⊔	Square Cup
(char-name '|sqcup| (integer->char #x02294))
; ⊕	Circled Plus
(char-name '|oplus| (integer->char #x02295))
; ⊖	Circled Minus
(char-name '|ominus| (integer->char #x02296))
; ⊗	Circled Times
(char-name '|otimes| (integer->char #x02297))
; ⊘	Circled Division Slash
(char-name '|oslash| (integer->char #x02298))
; ⊙	Circled Dot Operator
(char-name '|odot| (integer->char #x02299))
; ⊚	Circled Ring Operator
(char-name '|circledcirc| (integer->char #x0229A))
; ⊛	Circled Asterisk Operator
(char-name '|circledast| (integer->char #x0229B))
; ⊜	Circled Equals
(char-name '|circledequal| (integer->char #x0229C))
; ⊝	Circled Dash
(char-name '|circleddash| (integer->char #x0229D))
; ⊞	Squared Plus
(char-name '|boxplus| (integer->char #x0229E))
; ⊟	Squared Minus
(char-name '|boxminus| (integer->char #x0229F))
; ⊠	Squared Times
(char-name '|boxtimes| (integer->char #x022A0))
; ⊡	Squared Dot Operator
(char-name '|boxdot| (integer->char #x022A1))
; ⊢	Right Tack
(char-name '|vdash| (integer->char #x022A2))
; ⊣	Left Tack
(char-name '|dashv| (integer->char #x022A3))
; ⊤	Down Tack
(char-name '|top| (integer->char #x022A4))
; ⊥	Up Tack
(char-name '|bot| (integer->char #x022A5))
; ⊧	Models
(char-name '|models| (integer->char #x022A7))
; ⊨	True
(char-name '|vDash| (integer->char #x022A8))
; ⊩	Forces
(char-name '|Vdash| (integer->char #x022A9))
; ⊪	Triple Vertical Bar Right Turnstile
(char-name '|Vvdash| (integer->char #x022AA))
; ⊫	Double Vertical Bar Double Right Turnstile
(char-name '|VDash| (integer->char #x022AB))
; ⊬	Does Not Prove
(char-name '|nvdash| (integer->char #x022AC))
; ⊭	Not True
(char-name '|nvDash| (integer->char #x022AD))
; ⊮	Does Not Force
(char-name '|nVdash| (integer->char #x022AE))
; ⊯	Negated Double Vertical Bar Double Right Turnstile
(char-name '|nVDash| (integer->char #x022AF))
; ⊰	Precedes Under Relation
(char-name '|prurel| (integer->char #x022B0))
; ⊱	Succeeds Under Relation
(char-name '|scurel| (integer->char #x022B1))
; ⊲	Normal Subgroup Of
(char-name '|vartriangleleft| (integer->char #x022B2))
; ⊳	Contains As Normal Subgroup
(char-name '|vartriangleright| (integer->char #x022B3))
; ⊴	Normal Subgroup Of Or Equal To
(char-name '|trianglelefteq| (integer->char #x022B4))
; ⊵	Contains As Normal Subgroup Or Equal To
(char-name '|trianglerighteq| (integer->char #x022B5))
; ⊶	Original Of
(char-name '|original| (integer->char #x022B6))
; ⊷	Image Of
(char-name '|image| (integer->char #x022B7))
; ⊸	Multimap
(char-name '|multimap| (integer->char #x022B8))
; ⊹	Hermitian Conjugate Matrix
(char-name '|hermitconjmatrix| (integer->char #x022B9))
; ⊺	Intercalate
(char-name '|intercal| (integer->char #x022BA))
; ⊻	Xor
(char-name '|veebar| (integer->char #x022BB))
; ⊻	Xor
(char-name '|xor| (integer->char #x022BB))
; ⊼	Nand
(char-name '|barwedge| (integer->char #x022BC))
; ⊽	Nor
(char-name '|barvee| (integer->char #x022BD))
; ⊾	Right Angle With Arc
(char-name '|rightanglearc| (integer->char #x022BE))
; ⊿	Right Triangle
(char-name '|varlrtriangle| (integer->char #x022BF))
; ⋀	N-Ary Logical And
(char-name '|bigwedge| (integer->char #x022C0))
; ⋁	N-Ary Logical Or
(char-name '|bigvee| (integer->char #x022C1))
; ⋂	N-Ary Intersection
(char-name '|bigcap| (integer->char #x022C2))
; ⋃	N-Ary Union
(char-name '|bigcup| (integer->char #x022C3))
; ⋄	Diamond Operator
(char-name '|diamond| (integer->char #x022C4))
; ⋅	Dot Operator
(char-name '|cdot| (integer->char #x022C5))
; ⋆	Star Operator
(char-name '|star| (integer->char #x022C6))
; ⋇	Division Times
(char-name '|divideontimes| (integer->char #x022C7))
; ⋈	Bowtie
(char-name '|bowtie| (integer->char #x022C8))
; ⋉	Left Normal Factor Semidirect Product
(char-name '|ltimes| (integer->char #x022C9))
; ⋊	Right Normal Factor Semidirect Product
(char-name '|rtimes| (integer->char #x022CA))
; ⋋	Left Semidirect Product
(char-name '|leftthreetimes| (integer->char #x022CB))
; ⋌	Right Semidirect Product
(char-name '|rightthreetimes| (integer->char #x022CC))
; ⋍	Reversed Tilde Equals
(char-name '|backsimeq| (integer->char #x022CD))
; ⋎	Curly Logical Or
(char-name '|curlyvee| (integer->char #x022CE))
; ⋏	Curly Logical And
(char-name '|curlywedge| (integer->char #x022CF))
; ⋐	Double Subset
(char-name '|Subset| (integer->char #x022D0))
; ⋑	Double Superset
(char-name '|Supset| (integer->char #x022D1))
; ⋒	Double Intersection
(char-name '|Cap| (integer->char #x022D2))
; ⋓	Double Union
(char-name '|Cup| (integer->char #x022D3))
; ⋔	Pitchfork
(char-name '|pitchfork| (integer->char #x022D4))
; ⋕	Equal And Parallel To
(char-name '|equalparallel| (integer->char #x022D5))
; ⋖	Less-Than With Dot / Less Than With Dot
(char-name '|lessdot| (integer->char #x022D6))
; ⋗	Greater-Than With Dot / Greater Than With Dot
(char-name '|gtrdot| (integer->char #x022D7))
; ⋘	Very Much Less-Than / Very Much Less Than
(char-name '|verymuchless| (integer->char #x022D8))
; ⋙	Very Much Greater-Than / Very Much Greater Than
(char-name '|ggg| (integer->char #x022D9))
; ⋚	Less-Than Equal To Or Greater-Than / Less Than Equal To Or Greater Than
(char-name '|lesseqgtr| (integer->char #x022DA))
; ⋛	Greater-Than Equal To Or Less-Than / Greater Than Equal To Or Less Than
(char-name '|gtreqless| (integer->char #x022DB))
; ⋜	Equal To Or Less-Than / Equal To Or Less Than
(char-name '|eqless| (integer->char #x022DC))
; ⋝	Equal To Or Greater-Than / Equal To Or Greater Than
(char-name '|eqgtr| (integer->char #x022DD))
; ⋞	Equal To Or Precedes
(char-name '|curlyeqprec| (integer->char #x022DE))
; ⋟	Equal To Or Succeeds
(char-name '|curlyeqsucc| (integer->char #x022DF))
; ⋠	Does Not Precede Or Equal
(char-name '|npreccurlyeq| (integer->char #x022E0))
; ⋡	Does Not Succeed Or Equal
(char-name '|nsucccurlyeq| (integer->char #x022E1))
; ⋢	Not Square Image Of Or Equal To
(char-name '|nsqsubseteq| (integer->char #x022E2))
; ⋣	Not Square Original Of Or Equal To
(char-name '|nsqsupseteq| (integer->char #x022E3))
; ⋤	Square Image Of Or Not Equal To
(char-name '|sqsubsetneq| (integer->char #x022E4))
; ⋥	Square Original Of Or Not Equal To
(char-name '|sqspne| (integer->char #x022E5))
; ⋦	Less-Than But Not Equivalent To / Less Than But Not Equivalent To
(char-name '|lnsim| (integer->char #x022E6))
; ⋧	Greater-Than But Not Equivalent To / Greater Than But Not Equivalent To
(char-name '|gnsim| (integer->char #x022E7))
; ⋨	Precedes But Not Equivalent To
(char-name '|precnsim| (integer->char #x022E8))
; ⋩	Succeeds But Not Equivalent To
(char-name '|succnsim| (integer->char #x022E9))
; ⋪	Not Normal Subgroup Of
(char-name '|ntriangleleft| (integer->char #x022EA))
; ⋫	Does Not Contain As Normal Subgroup
(char-name '|ntriangleright| (integer->char #x022EB))
; ⋬	Not Normal Subgroup Of Or Equal To
(char-name '|ntrianglelefteq| (integer->char #x022EC))
; ⋭	Does Not Contain As Normal Subgroup Or Equal
(char-name '|ntrianglerighteq| (integer->char #x022ED))
; ⋮	Vertical Ellipsis
(char-name '|vdots| (integer->char #x022EE))
; ⋯	Midline Horizontal Ellipsis
(char-name '|cdots| (integer->char #x022EF))
; ⋰	Up Right Diagonal Ellipsis
(char-name '|adots| (integer->char #x022F0))
; ⋱	Down Right Diagonal Ellipsis
(char-name '|ddots| (integer->char #x022F1))
; ⋲	Element Of With Long Horizontal Stroke
(char-name '|disin| (integer->char #x022F2))
; ⋳	Element Of With Vertical Bar At End Of Horizontal Stroke
(char-name '|varisins| (integer->char #x022F3))
; ⋴	Small Element Of With Vertical Bar At End Of Horizontal Stroke
(char-name '|isins| (integer->char #x022F4))
; ⋵	Element Of With Dot Above
(char-name '|isindot| (integer->char #x022F5))
; ⋶	Element Of With Overbar
(char-name '|varisinobar| (integer->char #x022F6))
; ⋷	Small Element Of With Overbar
(char-name '|isinobar| (integer->char #x022F7))
; ⋸	Element Of With Underbar
(char-name '|isinvb| (integer->char #x022F8))
; ⋹	Element Of With Two Horizontal Strokes
(char-name '|isinE| (integer->char #x022F9))
; ⋺	Contains With Long Horizontal Stroke
(char-name '|nisd| (integer->char #x022FA))
; ⋻	Contains With Vertical Bar At End Of Horizontal Stroke
(char-name '|varnis| (integer->char #x022FB))
; ⋼	Small Contains With Vertical Bar At End Of Horizontal Stroke
(char-name '|nis| (integer->char #x022FC))
; ⋽	Contains With Overbar
(char-name '|varniobar| (integer->char #x022FD))
; ⋾	Small Contains With Overbar
(char-name '|niobar| (integer->char #x022FE))
; ⋿	Z Notation Bag Membership
(char-name '|bagmember| (integer->char #x022FF))
; ⌀	Diameter Sign
(char-name '|diameter| (integer->char #x02300))
; ⌂	House
(char-name '|house| (integer->char #x02302))
; ⌅	Projective
(char-name '|varbarwedge| (integer->char #x02305))
; ⌆	Perspective
(char-name '|vardoublebarwedge| (integer->char #x02306))
; ⌈	Left Ceiling
(char-name '|lceil| (integer->char #x02308))
; ⌉	Right Ceiling
(char-name '|rceil| (integer->char #x02309))
; ⌊	Left Floor
(char-name '|lfloor| (integer->char #x0230A))
; ⌋	Right Floor
(char-name '|rfloor| (integer->char #x0230B))
; ⌐	Reversed Not Sign
(char-name '|invnot| (integer->char #x02310))
; ⌑	Square Lozenge
(char-name '|sqlozenge| (integer->char #x02311))
; ⌒	Arc
(char-name '|profline| (integer->char #x02312))
; ⌓	Segment
(char-name '|profsurf| (integer->char #x02313))
; ⌕	Telephone Recorder
(char-name '|recorder| (integer->char #x02315))
; ⌗	Viewdata Square
(char-name '|viewdata| (integer->char #x02317))
; ⌙	Turned Not Sign
(char-name '|turnednot| (integer->char #x02319))
; ⌚	Watch
(char-name '|:watch:| (integer->char #x0231A))
; ⌛	Hourglass
(char-name '|:hourglass:| (integer->char #x0231B))
; ⌜	Top Left Corner
(char-name '|ulcorner| (integer->char #x0231C))
; ⌝	Top Right Corner
(char-name '|urcorner| (integer->char #x0231D))
; ⌞	Bottom Left Corner
(char-name '|llcorner| (integer->char #x0231E))
; ⌟	Bottom Right Corner
(char-name '|lrcorner| (integer->char #x0231F))
; ⌢	Frown
(char-name '|frown| (integer->char #x02322))
; ⌣	Smile
(char-name '|smile| (integer->char #x02323))
; ⌬	Benzene Ring
(char-name '|varhexagonlrbonds| (integer->char #x0232C))
; ⌲	Conical Taper
(char-name '|conictaper| (integer->char #x02332))
; ⌶	Apl Functional Symbol I-Beam
(char-name '|topbot| (integer->char #x02336))
; ⌽	Apl Functional Symbol Circle Stile
(char-name '|obar| (integer->char #x0233D))
; ⌿	Apl Functional Symbol Slash Bar
(char-name '|notslash| (integer->char #x0233F))
; ⍀	Apl Functional Symbol Backslash Bar
(char-name '|notbackslash| (integer->char #x02340))
; ⍓	Apl Functional Symbol Quad Up Caret
(char-name '|boxupcaret| (integer->char #x02353))
; ⍰	Apl Functional Symbol Quad Question
(char-name '|boxquestion| (integer->char #x02370))
; ⎔	Software-Function Symbol
(char-name '|hexagon| (integer->char #x02394))
; ⎣	Left Square Bracket Lower Corner
(char-name '|dlcorn| (integer->char #x023A3))
; ⎰	Upper Left Or Lower Right Curly Bracket Section
(char-name '|lmoustache| (integer->char #x023B0))
; ⎱	Upper Right Or Lower Left Curly Bracket Section
(char-name '|rmoustache| (integer->char #x023B1))
; ⎴	Top Square Bracket
(char-name '|overbracket| (integer->char #x023B4))
; ⎵	Bottom Square Bracket
(char-name '|underbracket| (integer->char #x023B5))
; ⎶	Bottom Square Bracket Over Top Square Bracket
(char-name '|bbrktbrk| (integer->char #x023B6))
; ⎷	Radical Symbol Bottom
(char-name '|sqrtbottom| (integer->char #x023B7))
; ⎸	Left Vertical Box Line
(char-name '|lvboxline| (integer->char #x023B8))
; ⎹	Right Vertical Box Line
(char-name '|rvboxline| (integer->char #x023B9))
; ⏎	Return Symbol
(char-name '|varcarriagereturn| (integer->char #x023CE))
; ⏞	Top Curly Bracket
(char-name '|overbrace| (integer->char #x023DE))
; ⏟	Bottom Curly Bracket
(char-name '|underbrace| (integer->char #x023DF))
; ⏢	White Trapezium
(char-name '|trapezium| (integer->char #x023E2))
; ⏣	Benzene Ring With Circle
(char-name '|benzenr| (integer->char #x023E3))
; ⏤	Straightness
(char-name '|strns| (integer->char #x023E4))
; ⏥	Flatness
(char-name '|fltns| (integer->char #x023E5))
; ⏦	Ac Current
(char-name '|accurrent| (integer->char #x023E6))
; ⏧	Electrical Intersection
(char-name '|elinters| (integer->char #x023E7))
; ⏩	Black Right-Pointing Double Triangle
(char-name '|:fast_forward:| (integer->char #x023E9))
; ⏪	Black Left-Pointing Double Triangle
(char-name '|:rewind:| (integer->char #x023EA))
; ⏫	Black Up-Pointing Double Triangle
(char-name '|:arrow_double_up:| (integer->char #x023EB))
; ⏬	Black Down-Pointing Double Triangle
(char-name '|:arrow_double_down:| (integer->char #x023EC))
; ⏰	Alarm Clock
(char-name '|:alarm_clock:| (integer->char #x023F0))
; ⏳	Hourglass With Flowing Sand
(char-name '|:hourglass_flowing_sand:| (integer->char #x023F3))
; ␢	Blank Symbol / Blank
(char-name '|blanksymbol| (integer->char #x02422))
; ␣	Open Box
(char-name '|visiblespace| (integer->char #x02423))
; Ⓜ	Circled Latin Capital Letter M
(char-name '|:m:| (integer->char #x024C2))
; Ⓢ	Circled Latin Capital Letter S
(char-name '|circledS| (integer->char #x024C8))
; ┆	Box Drawings Light Triple Dash Vertical / Forms Light Triple Dash Vertical
(char-name '|dshfnc| (integer->char #x02506))
; ┙	Box Drawings Up Light And Left Heavy / Forms Up Light And Left Heavy
(char-name '|sqfnw| (integer->char #x02519))
; ╱	Box Drawings Light Diagonal Upper Right To Lower Left / Forms Light Diagonal Upper Right To Lower Left
(char-name '|diagup| (integer->char #x02571))
; ╲	Box Drawings Light Diagonal Upper Left To Lower Right / Forms Light Diagonal Upper Left To Lower Right
(char-name '|diagdown| (integer->char #x02572))
; ▀	Upper Half Block
(char-name '|blockuphalf| (integer->char #x02580))
; ▄	Lower Half Block
(char-name '|blocklowhalf| (integer->char #x02584))
; █	Full Block
(char-name '|blockfull| (integer->char #x02588))
; ▌	Left Half Block
(char-name '|blocklefthalf| (integer->char #x0258C))
; ▐	Right Half Block
(char-name '|blockrighthalf| (integer->char #x02590))
; ░	Light Shade
(char-name '|blockqtrshaded| (integer->char #x02591))
; ▒	Medium Shade
(char-name '|blockhalfshaded| (integer->char #x02592))
; ▓	Dark Shade
(char-name '|blockthreeqtrshaded| (integer->char #x02593))
; ■	Black Square
(char-name '|blacksquare| (integer->char #x025A0))
; □	White Square
(char-name '|square| (integer->char #x025A1))
; ▢	White Square With Rounded Corners
(char-name '|squoval| (integer->char #x025A2))
; ▣	White Square Containing Black Small Square
(char-name '|blackinwhitesquare| (integer->char #x025A3))
; ▤	Square With Horizontal Fill
(char-name '|squarehfill| (integer->char #x025A4))
; ▥	Square With Vertical Fill
(char-name '|squarevfill| (integer->char #x025A5))
; ▦	Square With Orthogonal Crosshatch Fill
(char-name '|squarehvfill| (integer->char #x025A6))
; ▧	Square With Upper Left To Lower Right Fill
(char-name '|squarenwsefill| (integer->char #x025A7))
; ▨	Square With Upper Right To Lower Left Fill
(char-name '|squareneswfill| (integer->char #x025A8))
; ▩	Square With Diagonal Crosshatch Fill
(char-name '|squarecrossfill| (integer->char #x025A9))
; ▪	Black Small Square
(char-name '|smblksquare| (integer->char #x025AA))
; ▪	Black Small Square
(char-name '|:black_small_square:| (integer->char #x025AA))
; ▫	White Small Square
(char-name '|smwhtsquare| (integer->char #x025AB))
; ▫	White Small Square
(char-name '|:white_small_square:| (integer->char #x025AB))
; ▬	Black Rectangle
(char-name '|hrectangleblack| (integer->char #x025AC))
; ▭	White Rectangle
(char-name '|hrectangle| (integer->char #x025AD))
; ▮	Black Vertical Rectangle
(char-name '|vrectangleblack| (integer->char #x025AE))
; ▯	White Vertical Rectangle
(char-name '|vrecto| (integer->char #x025AF))
; ▰	Black Parallelogram
(char-name '|parallelogramblack| (integer->char #x025B0))
; ▱	White Parallelogram
(char-name '|parallelogram| (integer->char #x025B1))
; ▲	Black Up-Pointing Triangle / Black Up Pointing Triangle
(char-name '|bigblacktriangleup| (integer->char #x025B2))
; △	White Up-Pointing Triangle / White Up Pointing Triangle
(char-name '|bigtriangleup| (integer->char #x025B3))
; ▴	Black Up-Pointing Small Triangle / Black Up Pointing Small Triangle
(char-name '|blacktriangle| (integer->char #x025B4))
; ▵	White Up-Pointing Small Triangle / White Up Pointing Small Triangle
(char-name '|vartriangle| (integer->char #x025B5))
; ▶	Black Right-Pointing Triangle / Black Right Pointing Triangle
(char-name '|blacktriangleright| (integer->char #x025B6))
; ▶	Black Right-Pointing Triangle / Black Right Pointing Triangle
(char-name '|:arrow_forward:| (integer->char #x025B6))
; ▷	White Right-Pointing Triangle / White Right Pointing Triangle
(char-name '|triangleright| (integer->char #x025B7))
; ▸	Black Right-Pointing Small Triangle / Black Right Pointing Small Triangle
(char-name '|smallblacktriangleright| (integer->char #x025B8))
; ▹	White Right-Pointing Small Triangle / White Right Pointing Small Triangle
(char-name '|smalltriangleright| (integer->char #x025B9))
; ►	Black Right-Pointing Pointer / Black Right Pointing Pointer
(char-name '|blackpointerright| (integer->char #x025BA))
; ▻	White Right-Pointing Pointer / White Right Pointing Pointer
(char-name '|whitepointerright| (integer->char #x025BB))
; ▼	Black Down-Pointing Triangle / Black Down Pointing Triangle
(char-name '|bigblacktriangledown| (integer->char #x025BC))
; ▽	White Down-Pointing Triangle / White Down Pointing Triangle
(char-name '|bigtriangledown| (integer->char #x025BD))
; ▾	Black Down-Pointing Small Triangle / Black Down Pointing Small Triangle
(char-name '|blacktriangledown| (integer->char #x025BE))
; ▿	White Down-Pointing Small Triangle / White Down Pointing Small Triangle
(char-name '|triangledown| (integer->char #x025BF))
; ◀	Black Left-Pointing Triangle / Black Left Pointing Triangle
(char-name '|blacktriangleleft| (integer->char #x025C0))
; ◀	Black Left-Pointing Triangle / Black Left Pointing Triangle
(char-name '|:arrow_backward:| (integer->char #x025C0))
; ◁	White Left-Pointing Triangle / White Left Pointing Triangle
(char-name '|triangleleft| (integer->char #x025C1))
; ◂	Black Left-Pointing Small Triangle / Black Left Pointing Small Triangle
(char-name '|smallblacktriangleleft| (integer->char #x025C2))
; ◃	White Left-Pointing Small Triangle / White Left Pointing Small Triangle
(char-name '|smalltriangleleft| (integer->char #x025C3))
; ◄	Black Left-Pointing Pointer / Black Left Pointing Pointer
(char-name '|blackpointerleft| (integer->char #x025C4))
; ◅	White Left-Pointing Pointer / White Left Pointing Pointer
(char-name '|whitepointerleft| (integer->char #x025C5))
; ◆	Black Diamond
(char-name '|mdlgblkdiamond| (integer->char #x025C6))
; ◇	White Diamond
(char-name '|mdlgwhtdiamond| (integer->char #x025C7))
; ◈	White Diamond Containing Black Small Diamond
(char-name '|blackinwhitediamond| (integer->char #x025C8))
; ◉	Fisheye
(char-name '|fisheye| (integer->char #x025C9))
; ◊	Lozenge
(char-name '|lozenge| (integer->char #x025CA))
; ○	White Circle
(char-name '|bigcirc| (integer->char #x025CB))
; ◌	Dotted Circle
(char-name '|dottedcircle| (integer->char #x025CC))
; ◍	Circle With Vertical Fill
(char-name '|circlevertfill| (integer->char #x025CD))
; ◎	Bullseye
(char-name '|bullseye| (integer->char #x025CE))
; ●	Black Circle
(char-name '|mdlgblkcircle| (integer->char #x025CF))
; ◐	Circle With Left Half Black
(char-name '|cirfl| (integer->char #x025D0))
; ◑	Circle With Right Half Black
(char-name '|cirfr| (integer->char #x025D1))
; ◒	Circle With Lower Half Black
(char-name '|cirfb| (integer->char #x025D2))
; ◓	Circle With Upper Half Black
(char-name '|circletophalfblack| (integer->char #x025D3))
; ◔	Circle With Upper Right Quadrant Black
(char-name '|circleurquadblack| (integer->char #x025D4))
; ◕	Circle With All But Upper Left Quadrant Black
(char-name '|blackcircleulquadwhite| (integer->char #x025D5))
; ◖	Left Half Black Circle
(char-name '|blacklefthalfcircle| (integer->char #x025D6))
; ◗	Right Half Black Circle
(char-name '|blackrighthalfcircle| (integer->char #x025D7))
; ◘	Inverse Bullet
(char-name '|rvbull| (integer->char #x025D8))
; ◙	Inverse White Circle
(char-name '|inversewhitecircle| (integer->char #x025D9))
; ◚	Upper Half Inverse White Circle
(char-name '|invwhiteupperhalfcircle| (integer->char #x025DA))
; ◛	Lower Half Inverse White Circle
(char-name '|invwhitelowerhalfcircle| (integer->char #x025DB))
; ◜	Upper Left Quadrant Circular Arc
(char-name '|ularc| (integer->char #x025DC))
; ◝	Upper Right Quadrant Circular Arc
(char-name '|urarc| (integer->char #x025DD))
; ◞	Lower Right Quadrant Circular Arc
(char-name '|lrarc| (integer->char #x025DE))
; ◟	Lower Left Quadrant Circular Arc
(char-name '|llarc| (integer->char #x025DF))
; ◠	Upper Half Circle
(char-name '|topsemicircle| (integer->char #x025E0))
; ◡	Lower Half Circle
(char-name '|botsemicircle| (integer->char #x025E1))
; ◢	Black Lower Right Triangle
(char-name '|lrblacktriangle| (integer->char #x025E2))
; ◣	Black Lower Left Triangle
(char-name '|llblacktriangle| (integer->char #x025E3))
; ◤	Black Upper Left Triangle
(char-name '|ulblacktriangle| (integer->char #x025E4))
; ◥	Black Upper Right Triangle
(char-name '|urblacktriangle| (integer->char #x025E5))
; ◦	White Bullet
(char-name '|smwhtcircle| (integer->char #x025E6))
; ◧	Square With Left Half Black
(char-name '|sqfl| (integer->char #x025E7))
; ◨	Square With Right Half Black
(char-name '|sqfr| (integer->char #x025E8))
; ◩	Square With Upper Left Diagonal Half Black
(char-name '|squareulblack| (integer->char #x025E9))
; ◪	Square With Lower Right Diagonal Half Black
(char-name '|sqfse| (integer->char #x025EA))
; ◫	White Square With Vertical Bisecting Line
(char-name '|boxbar| (integer->char #x025EB))
; ◬	White Up-Pointing Triangle With Dot / White Up Pointing Triangle With Dot
(char-name '|trianglecdot| (integer->char #x025EC))
; ◭	Up-Pointing Triangle With Left Half Black / Up Pointing Triangle With Left Half Black
(char-name '|triangleleftblack| (integer->char #x025ED))
; ◮	Up-Pointing Triangle With Right Half Black / Up Pointing Triangle With Right Half Black
(char-name '|trianglerightblack| (integer->char #x025EE))
; ◯	Large Circle
(char-name '|lgwhtcircle| (integer->char #x025EF))
; ◰	White Square With Upper Left Quadrant
(char-name '|squareulquad| (integer->char #x025F0))
; ◱	White Square With Lower Left Quadrant
(char-name '|squarellquad| (integer->char #x025F1))
; ◲	White Square With Lower Right Quadrant
(char-name '|squarelrquad| (integer->char #x025F2))
; ◳	White Square With Upper Right Quadrant
(char-name '|squareurquad| (integer->char #x025F3))
; ◴	White Circle With Upper Left Quadrant
(char-name '|circleulquad| (integer->char #x025F4))
; ◵	White Circle With Lower Left Quadrant
(char-name '|circlellquad| (integer->char #x025F5))
; ◶	White Circle With Lower Right Quadrant
(char-name '|circlelrquad| (integer->char #x025F6))
; ◷	White Circle With Upper Right Quadrant
(char-name '|circleurquad| (integer->char #x025F7))
; ◸	Upper Left Triangle
(char-name '|ultriangle| (integer->char #x025F8))
; ◹	Upper Right Triangle
(char-name '|urtriangle| (integer->char #x025F9))
; ◺	Lower Left Triangle
(char-name '|lltriangle| (integer->char #x025FA))
; ◻	White Medium Square
(char-name '|mdwhtsquare| (integer->char #x025FB))
; ◻	White Medium Square
(char-name '|:white_medium_square:| (integer->char #x025FB))
; ◼	Black Medium Square
(char-name '|mdblksquare| (integer->char #x025FC))
; ◼	Black Medium Square
(char-name '|:black_medium_square:| (integer->char #x025FC))
; ◽	White Medium Small Square
(char-name '|mdsmwhtsquare| (integer->char #x025FD))
; ◽	White Medium Small Square
(char-name '|:white_medium_small_square:| (integer->char #x025FD))
; ◾	Black Medium Small Square
(char-name '|mdsmblksquare| (integer->char #x025FE))
; ◾	Black Medium Small Square
(char-name '|:black_medium_small_square:| (integer->char #x025FE))
; ◿	Lower Right Triangle
(char-name '|lrtriangle| (integer->char #x025FF))
; ☀	Black Sun With Rays
(char-name '|:sunny:| (integer->char #x02600))
; ☁	Cloud
(char-name '|:cloud:| (integer->char #x02601))
; ★	Black Star
(char-name '|bigstar| (integer->char #x02605))
; ☆	White Star
(char-name '|bigwhitestar| (integer->char #x02606))
; ☉	Sun
(char-name '|astrosun| (integer->char #x02609))
; ☎	Black Telephone
(char-name '|:phone:| (integer->char #x0260E))
; ☑	Ballot Box With Check
(char-name '|:ballot_box_with_check:| (integer->char #x02611))
; ☔	Umbrella With Rain Drops
(char-name '|:umbrella:| (integer->char #x02614))
; ☕	Hot Beverage
(char-name '|:coffee:| (integer->char #x02615))
; ☝	White Up Pointing Index
(char-name '|:point_up:| (integer->char #x0261D))
; ☡	Caution Sign
(char-name '|danger| (integer->char #x02621))
; ☺	White Smiling Face
(char-name '|:relaxed:| (integer->char #x0263A))
; ☻	Black Smiling Face
(char-name '|blacksmiley| (integer->char #x0263B))
; ☼	White Sun With Rays
(char-name '|sun| (integer->char #x0263C))
; ☽	First Quarter Moon
(char-name '|rightmoon| (integer->char #x0263D))
; ☾	Last Quarter Moon
(char-name '|leftmoon| (integer->char #x0263E))
; ☿	Mercury
(char-name '|mercury| (integer->char #x0263F))
; ♀	Female Sign
(char-name '|venus| (integer->char #x02640))
; ♀	Female Sign
(char-name '|female| (integer->char #x02640))
; ♂	Male Sign
(char-name '|male| (integer->char #x02642))
; ♂	Male Sign
(char-name '|mars| (integer->char #x02642))
; ♃	Jupiter
(char-name '|jupiter| (integer->char #x02643))
; ♄	Saturn
(char-name '|saturn| (integer->char #x02644))
; ♅	Uranus
(char-name '|uranus| (integer->char #x02645))
; ♆	Neptune
(char-name '|neptune| (integer->char #x02646))
; ♇	Pluto
(char-name '|pluto| (integer->char #x02647))
; ♈	Aries
(char-name '|aries| (integer->char #x02648))
; ♈	Aries
(char-name '|:aries:| (integer->char #x02648))
; ♉	Taurus
(char-name '|taurus| (integer->char #x02649))
; ♉	Taurus
(char-name '|:taurus:| (integer->char #x02649))
; ♊	Gemini
(char-name '|gemini| (integer->char #x0264A))
; ♊	Gemini
(char-name '|:gemini:| (integer->char #x0264A))
; ♋	Cancer
(char-name '|cancer| (integer->char #x0264B))
; ♋	Cancer
(char-name '|:cancer:| (integer->char #x0264B))
; ♌	Leo
(char-name '|leo| (integer->char #x0264C))
; ♌	Leo
(char-name '|:leo:| (integer->char #x0264C))
; ♍	Virgo
(char-name '|virgo| (integer->char #x0264D))
; ♍	Virgo
(char-name '|:virgo:| (integer->char #x0264D))
; ♎	Libra
(char-name '|libra| (integer->char #x0264E))
; ♎	Libra
(char-name '|:libra:| (integer->char #x0264E))
; ♏	Scorpius
(char-name '|scorpio| (integer->char #x0264F))
; ♏	Scorpius
(char-name '|:scorpius:| (integer->char #x0264F))
; ♐	Sagittarius
(char-name '|sagittarius| (integer->char #x02650))
; ♐	Sagittarius
(char-name '|:sagittarius:| (integer->char #x02650))
; ♑	Capricorn
(char-name '|capricornus| (integer->char #x02651))
; ♑	Capricorn
(char-name '|:capricorn:| (integer->char #x02651))
; ♒	Aquarius
(char-name '|aquarius| (integer->char #x02652))
; ♒	Aquarius
(char-name '|:aquarius:| (integer->char #x02652))
; ♓	Pisces
(char-name '|pisces| (integer->char #x02653))
; ♓	Pisces
(char-name '|:pisces:| (integer->char #x02653))
; ♠	Black Spade Suit
(char-name '|spadesuit| (integer->char #x02660))
; ♠	Black Spade Suit
(char-name '|:spades:| (integer->char #x02660))
; ♡	White Heart Suit
(char-name '|heartsuit| (integer->char #x02661))
; ♢	White Diamond Suit
(char-name '|diamondsuit| (integer->char #x02662))
; ♣	Black Club Suit
(char-name '|clubsuit| (integer->char #x02663))
; ♣	Black Club Suit
(char-name '|:clubs:| (integer->char #x02663))
; ♤	White Spade Suit
(char-name '|varspadesuit| (integer->char #x02664))
; ♥	Black Heart Suit
(char-name '|varheartsuit| (integer->char #x02665))
; ♥	Black Heart Suit
(char-name '|:hearts:| (integer->char #x02665))
; ♦	Black Diamond Suit
(char-name '|vardiamondsuit| (integer->char #x02666))
; ♦	Black Diamond Suit
(char-name '|:diamonds:| (integer->char #x02666))
; ♧	White Club Suit
(char-name '|varclubsuit| (integer->char #x02667))
; ♨	Hot Springs
(char-name '|:hotsprings:| (integer->char #x02668))
; ♩	Quarter Note
(char-name '|quarternote| (integer->char #x02669))
; ♪	Eighth Note
(char-name '|eighthnote| (integer->char #x0266A))
; ♫	Beamed Eighth Notes / Barred Eighth Notes
(char-name '|twonotes| (integer->char #x0266B))
; ♭	Music Flat Sign / Flat
(char-name '|flat| (integer->char #x0266D))
; ♮	Music Natural Sign / Natural
(char-name '|natural| (integer->char #x0266E))
; ♯	Music Sharp Sign / Sharp
(char-name '|sharp| (integer->char #x0266F))
; ♻	Black Universal Recycling Symbol
(char-name '|:recycle:| (integer->char #x0267B))
; ♾	Permanent Paper Sign
(char-name '|acidfree| (integer->char #x0267E))
; ♿	Wheelchair Symbol
(char-name '|:wheelchair:| (integer->char #x0267F))
; ⚀	Die Face-1
(char-name '|dicei| (integer->char #x02680))
; ⚁	Die Face-2
(char-name '|diceii| (integer->char #x02681))
; ⚂	Die Face-3
(char-name '|diceiii| (integer->char #x02682))
; ⚃	Die Face-4
(char-name '|diceiv| (integer->char #x02683))
; ⚄	Die Face-5
(char-name '|dicev| (integer->char #x02684))
; ⚅	Die Face-6
(char-name '|dicevi| (integer->char #x02685))
; ⚆	White Circle With Dot Right
(char-name '|circledrightdot| (integer->char #x02686))
; ⚇	White Circle With Two Dots
(char-name '|circledtwodots| (integer->char #x02687))
; ⚈	Black Circle With White Dot Right
(char-name '|blackcircledrightdot| (integer->char #x02688))
; ⚉	Black Circle With Two White Dots
(char-name '|blackcircledtwodots| (integer->char #x02689))
; ⚓	Anchor
(char-name '|:anchor:| (integer->char #x02693))
; ⚠	Warning Sign
(char-name '|:warning:| (integer->char #x026A0))
; ⚡	High Voltage Sign
(char-name '|:zap:| (integer->char #x026A1))
; ⚥	Male And Female Sign
(char-name '|hermaphrodite| (integer->char #x026A5))
; ⚪	Medium White Circle
(char-name '|mdwhtcircle| (integer->char #x026AA))
; ⚪	Medium White Circle
(char-name '|:white_circle:| (integer->char #x026AA))
; ⚫	Medium Black Circle
(char-name '|mdblkcircle| (integer->char #x026AB))
; ⚫	Medium Black Circle
(char-name '|:black_circle:| (integer->char #x026AB))
; ⚬	Medium Small White Circle
(char-name '|mdsmwhtcircle| (integer->char #x026AC))
; ⚲	Neuter
(char-name '|neuter| (integer->char #x026B2))
; ⚽	Soccer Ball
(char-name '|:soccer:| (integer->char #x026BD))
; ⚾	Baseball
(char-name '|:baseball:| (integer->char #x026BE))
; ⛄	Snowman Without Snow
(char-name '|:snowman:| (integer->char #x026C4))
; ⛅	Sun Behind Cloud
(char-name '|:partly_sunny:| (integer->char #x026C5))
; ⛎	Ophiuchus
(char-name '|:ophiuchus:| (integer->char #x026CE))
; ⛔	No Entry
(char-name '|:no_entry:| (integer->char #x026D4))
; ⛪	Church
(char-name '|:church:| (integer->char #x026EA))
; ⛲	Fountain
(char-name '|:fountain:| (integer->char #x026F2))
; ⛳	Flag In Hole
(char-name '|:golf:| (integer->char #x026F3))
; ⛵	Sailboat
(char-name '|:boat:| (integer->char #x026F5))
; ⛺	Tent
(char-name '|:tent:| (integer->char #x026FA))
; ⛽	Fuel Pump
(char-name '|:fuelpump:| (integer->char #x026FD))
; ✂	Black Scissors
(char-name '|:scissors:| (integer->char #x02702))
; ✅	White Heavy Check Mark
(char-name '|:white_check_mark:| (integer->char #x02705))
; ✈	Airplane
(char-name '|:airplane:| (integer->char #x02708))
; ✉	Envelope
(char-name '|:email:| (integer->char #x02709))
; ✊	Raised Fist
(char-name '|:fist:| (integer->char #x0270A))
; ✋	Raised Hand
(char-name '|:hand:| (integer->char #x0270B))
; ✌	Victory Hand
(char-name '|:v:| (integer->char #x0270C))
; ✏	Pencil
(char-name '|:pencil2:| (integer->char #x0270F))
; ✒	Black Nib
(char-name '|:black_nib:| (integer->char #x02712))
; ✓	Check Mark
(char-name '|checkmark| (integer->char #x02713))
; ✔	Heavy Check Mark
(char-name '|:heavy_check_mark:| (integer->char #x02714))
; ✖	Heavy Multiplication X
(char-name '|:heavy_multiplication_x:| (integer->char #x02716))
; ✠	Maltese Cross
(char-name '|maltese| (integer->char #x02720))
; ✨	Sparkles
(char-name '|:sparkles:| (integer->char #x02728))
; ✪	Circled White Star
(char-name '|circledstar| (integer->char #x0272A))
; ✳	Eight Spoked Asterisk
(char-name '|:eight_spoked_asterisk:| (integer->char #x02733))
; ✴	Eight Pointed Black Star
(char-name '|:eight_pointed_black_star:| (integer->char #x02734))
; ✶	Six Pointed Black Star
(char-name '|varstar| (integer->char #x02736))
; ✽	Heavy Teardrop-Spoked Asterisk
(char-name '|dingasterisk| (integer->char #x0273D))
; ❄	Snowflake
(char-name '|:snowflake:| (integer->char #x02744))
; ❇	Sparkle
(char-name '|:sparkle:| (integer->char #x02747))
; ❌	Cross Mark
(char-name '|:x:| (integer->char #x0274C))
; ❎	Negative Squared Cross Mark
(char-name '|:negative_squared_cross_mark:| (integer->char #x0274E))
; ❓	Black Question Mark Ornament
(char-name '|:question:| (integer->char #x02753))
; ❔	White Question Mark Ornament
(char-name '|:grey_question:| (integer->char #x02754))
; ❕	White Exclamation Mark Ornament
(char-name '|:grey_exclamation:| (integer->char #x02755))
; ❗	Heavy Exclamation Mark Symbol
(char-name '|:exclamation:| (integer->char #x02757))
; ❤	Heavy Black Heart
(char-name '|:heart:| (integer->char #x02764))
; ➕	Heavy Plus Sign
(char-name '|:heavy_plus_sign:| (integer->char #x02795))
; ➖	Heavy Minus Sign
(char-name '|:heavy_minus_sign:| (integer->char #x02796))
; ➗	Heavy Division Sign
(char-name '|:heavy_division_sign:| (integer->char #x02797))
; ➛	Drafting Point Rightwards Arrow / Drafting Point Right Arrow
(char-name '|draftingarrow| (integer->char #x0279B))
; ➡	Black Rightwards Arrow / Black Right Arrow
(char-name '|:arrow_right:| (integer->char #x027A1))
; ➰	Curly Loop
(char-name '|:curly_loop:| (integer->char #x027B0))
; ➿	Double Curly Loop
(char-name '|:loop:| (integer->char #x027BF))
; ⟀	Three Dimensional Angle
(char-name '|threedangle| (integer->char #x027C0))
; ⟁	White Triangle Containing Small White Triangle
(char-name '|whiteinwhitetriangle| (integer->char #x027C1))
; ⟂	Perpendicular
(char-name '|perp| (integer->char #x027C2))
; ⟈	Reverse Solidus Preceding Subset
(char-name '|bsolhsub| (integer->char #x027C8))
; ⟉	Superset Preceding Solidus
(char-name '|suphsol| (integer->char #x027C9))
; ⟑	And With Dot
(char-name '|wedgedot| (integer->char #x027D1))
; ⟒	Element Of Opening Upwards
(char-name '|upin| (integer->char #x027D2))
; ⟕	Left Outer Join
(char-name '|leftouterjoin| (integer->char #x027D5))
; ⟖	Right Outer Join
(char-name '|rightouterjoin| (integer->char #x027D6))
; ⟗	Full Outer Join
(char-name '|fullouterjoin| (integer->char #x027D7))
; ⟘	Large Up Tack
(char-name '|bigbot| (integer->char #x027D8))
; ⟙	Large Down Tack
(char-name '|bigtop| (integer->char #x027D9))
; ⟦	Mathematical Left White Square Bracket
(char-name '|llbracket| (integer->char #x027E6))
; ⟦	Mathematical Left White Square Bracket
(char-name '|openbracketleft| (integer->char #x027E6))
; ⟧	Mathematical Right White Square Bracket
(char-name '|openbracketright| (integer->char #x027E7))
; ⟧	Mathematical Right White Square Bracket
(char-name '|rrbracket| (integer->char #x027E7))
; ⟨	Mathematical Left Angle Bracket
(char-name '|langle| (integer->char #x027E8))
; ⟩	Mathematical Right Angle Bracket
(char-name '|rangle| (integer->char #x027E9))
; ⟰	Upwards Quadruple Arrow
(char-name '|UUparrow| (integer->char #x027F0))
; ⟱	Downwards Quadruple Arrow
(char-name '|DDownarrow| (integer->char #x027F1))
; ⟵	Long Leftwards Arrow
(char-name '|longleftarrow| (integer->char #x027F5))
; ⟶	Long Rightwards Arrow
(char-name '|longrightarrow| (integer->char #x027F6))
; ⟷	Long Left Right Arrow
(char-name '|longleftrightarrow| (integer->char #x027F7))
; ⟸	Long Leftwards Double Arrow
(char-name '|impliedby| (integer->char #x027F8))
; ⟸	Long Leftwards Double Arrow
(char-name '|Longleftarrow| (integer->char #x027F8))
; ⟹	Long Rightwards Double Arrow
(char-name '|implies| (integer->char #x027F9))
; ⟹	Long Rightwards Double Arrow
(char-name '|Longrightarrow| (integer->char #x027F9))
; ⟺	Long Left Right Double Arrow
(char-name '|Longleftrightarrow| (integer->char #x027FA))
; ⟺	Long Left Right Double Arrow
(char-name '|iff| (integer->char #x027FA))
; ⟻	Long Leftwards Arrow From Bar
(char-name '|longmapsfrom| (integer->char #x027FB))
; ⟼	Long Rightwards Arrow From Bar
(char-name '|longmapsto| (integer->char #x027FC))
; ⟽	Long Leftwards Double Arrow From Bar
(char-name '|Longmapsfrom| (integer->char #x027FD))
; ⟾	Long Rightwards Double Arrow From Bar
(char-name '|Longmapsto| (integer->char #x027FE))
; ⟿	Long Rightwards Squiggle Arrow
(char-name '|longrightsquigarrow| (integer->char #x027FF))
; ⤀	Rightwards Two-Headed Arrow With Vertical Stroke
(char-name '|nvtwoheadrightarrow| (integer->char #x02900))
; ⤁	Rightwards Two-Headed Arrow With Double Vertical Stroke
(char-name '|nVtwoheadrightarrow| (integer->char #x02901))
; ⤂	Leftwards Double Arrow With Vertical Stroke
(char-name '|nvLeftarrow| (integer->char #x02902))
; ⤃	Rightwards Double Arrow With Vertical Stroke
(char-name '|nvRightarrow| (integer->char #x02903))
; ⤄	Left Right Double Arrow With Vertical Stroke
(char-name '|nvLeftrightarrow| (integer->char #x02904))
; ⤅	Rightwards Two-Headed Arrow From Bar
(char-name '|twoheadmapsto| (integer->char #x02905))
; ⤆	Leftwards Double Arrow From Bar
(char-name '|Mapsfrom| (integer->char #x02906))
; ⤇	Rightwards Double Arrow From Bar
(char-name '|Mapsto| (integer->char #x02907))
; ⤈	Downwards Arrow With Horizontal Stroke
(char-name '|downarrowbarred| (integer->char #x02908))
; ⤉	Upwards Arrow With Horizontal Stroke
(char-name '|uparrowbarred| (integer->char #x02909))
; ⤊	Upwards Triple Arrow
(char-name '|Uuparrow| (integer->char #x0290A))
; ⤋	Downwards Triple Arrow
(char-name '|Ddownarrow| (integer->char #x0290B))
; ⤌	Leftwards Double Dash Arrow
(char-name '|leftbkarrow| (integer->char #x0290C))
; ⤍	Rightwards Double Dash Arrow
(char-name '|bkarow| (integer->char #x0290D))
; ⤎	Leftwards Triple Dash Arrow
(char-name '|leftdbkarrow| (integer->char #x0290E))
; ⤏	Rightwards Triple Dash Arrow
(char-name '|dbkarow| (integer->char #x0290F))
; ⤐	Rightwards Two-Headed Triple Dash Arrow
(char-name '|drbkarrow| (integer->char #x02910))
; ⤑	Rightwards Arrow With Dotted Stem
(char-name '|rightdotarrow| (integer->char #x02911))
; ⤒	Upwards Arrow To Bar
(char-name '|UpArrowBar| (integer->char #x02912))
; ⤓	Downwards Arrow To Bar
(char-name '|DownArrowBar| (integer->char #x02913))
; ⤔	Rightwards Arrow With Tail With Vertical Stroke
(char-name '|nvrightarrowtail| (integer->char #x02914))
; ⤕	Rightwards Arrow With Tail With Double Vertical Stroke
(char-name '|nVrightarrowtail| (integer->char #x02915))
; ⤖	Rightwards Two-Headed Arrow With Tail
(char-name '|twoheadrightarrowtail| (integer->char #x02916))
; ⤗	Rightwards Two-Headed Arrow With Tail With Vertical Stroke
(char-name '|nvtwoheadrightarrowtail| (integer->char #x02917))
; ⤘	Rightwards Two-Headed Arrow With Tail With Double Vertical Stroke
(char-name '|nVtwoheadrightarrowtail| (integer->char #x02918))
; ⤝	Leftwards Arrow To Black Diamond
(char-name '|diamondleftarrow| (integer->char #x0291D))
; ⤞	Rightwards Arrow To Black Diamond
(char-name '|rightarrowdiamond| (integer->char #x0291E))
; ⤟	Leftwards Arrow From Bar To Black Diamond
(char-name '|diamondleftarrowbar| (integer->char #x0291F))
; ⤠	Rightwards Arrow From Bar To Black Diamond
(char-name '|barrightarrowdiamond| (integer->char #x02920))
; ⤥	South East Arrow With Hook
(char-name '|hksearow| (integer->char #x02925))
; ⤦	South West Arrow With Hook
(char-name '|hkswarow| (integer->char #x02926))
; ⤧	North West Arrow And North East Arrow
(char-name '|tona| (integer->char #x02927))
; ⤨	North East Arrow And South East Arrow
(char-name '|toea| (integer->char #x02928))
; ⤩	South East Arrow And South West Arrow
(char-name '|tosa| (integer->char #x02929))
; ⤪	South West Arrow And North West Arrow
(char-name '|towa| (integer->char #x0292A))
; ⤫	Rising Diagonal Crossing Falling Diagonal
(char-name '|rdiagovfdiag| (integer->char #x0292B))
; ⤬	Falling Diagonal Crossing Rising Diagonal
(char-name '|fdiagovrdiag| (integer->char #x0292C))
; ⤭	South East Arrow Crossing North East Arrow
(char-name '|seovnearrow| (integer->char #x0292D))
; ⤮	North East Arrow Crossing South East Arrow
(char-name '|neovsearrow| (integer->char #x0292E))
; ⤯	Falling Diagonal Crossing North East Arrow
(char-name '|fdiagovnearrow| (integer->char #x0292F))
; ⤰	Rising Diagonal Crossing South East Arrow
(char-name '|rdiagovsearrow| (integer->char #x02930))
; ⤱	North East Arrow Crossing North West Arrow
(char-name '|neovnwarrow| (integer->char #x02931))
; ⤲	North West Arrow Crossing North East Arrow
(char-name '|nwovnearrow| (integer->char #x02932))
; ⤴	Arrow Pointing Rightwards Then Curving Upwards
(char-name '|:arrow_heading_up:| (integer->char #x02934))
; ⤵	Arrow Pointing Rightwards Then Curving Downwards
(char-name '|:arrow_heading_down:| (integer->char #x02935))
; ⥂	Rightwards Arrow Above Short Leftwards Arrow
(char-name '|Rlarr| (integer->char #x02942))
; ⥄	Short Rightwards Arrow Above Leftwards Arrow
(char-name '|rLarr| (integer->char #x02944))
; ⥅	Rightwards Arrow With Plus Below
(char-name '|rightarrowplus| (integer->char #x02945))
; ⥆	Leftwards Arrow With Plus Below
(char-name '|leftarrowplus| (integer->char #x02946))
; ⥇	Rightwards Arrow Through X
(char-name '|rarrx| (integer->char #x02947))
; ⥈	Left Right Arrow Through Small Circle
(char-name '|leftrightarrowcircle| (integer->char #x02948))
; ⥉	Upwards Two-Headed Arrow From Small Circle
(char-name '|twoheaduparrowcircle| (integer->char #x02949))
; ⥊	Left Barb Up Right Barb Down Harpoon
(char-name '|leftrightharpoonupdown| (integer->char #x0294A))
; ⥋	Left Barb Down Right Barb Up Harpoon
(char-name '|leftrightharpoondownup| (integer->char #x0294B))
; ⥌	Up Barb Right Down Barb Left Harpoon
(char-name '|updownharpoonrightleft| (integer->char #x0294C))
; ⥍	Up Barb Left Down Barb Right Harpoon
(char-name '|updownharpoonleftright| (integer->char #x0294D))
; ⥎	Left Barb Up Right Barb Up Harpoon
(char-name '|LeftRightVector| (integer->char #x0294E))
; ⥏	Up Barb Right Down Barb Right Harpoon
(char-name '|RightUpDownVector| (integer->char #x0294F))
; ⥐	Left Barb Down Right Barb Down Harpoon
(char-name '|DownLeftRightVector| (integer->char #x02950))
; ⥑	Up Barb Left Down Barb Left Harpoon
(char-name '|LeftUpDownVector| (integer->char #x02951))
; ⥒	Leftwards Harpoon With Barb Up To Bar
(char-name '|LeftVectorBar| (integer->char #x02952))
; ⥓	Rightwards Harpoon With Barb Up To Bar
(char-name '|RightVectorBar| (integer->char #x02953))
; ⥔	Upwards Harpoon With Barb Right To Bar
(char-name '|RightUpVectorBar| (integer->char #x02954))
; ⥕	Downwards Harpoon With Barb Right To Bar
(char-name '|RightDownVectorBar| (integer->char #x02955))
; ⥖	Leftwards Harpoon With Barb Down To Bar
(char-name '|DownLeftVectorBar| (integer->char #x02956))
; ⥗	Rightwards Harpoon With Barb Down To Bar
(char-name '|DownRightVectorBar| (integer->char #x02957))
; ⥘	Upwards Harpoon With Barb Left To Bar
(char-name '|LeftUpVectorBar| (integer->char #x02958))
; ⥙	Downwards Harpoon With Barb Left To Bar
(char-name '|LeftDownVectorBar| (integer->char #x02959))
; ⥚	Leftwards Harpoon With Barb Up From Bar
(char-name '|LeftTeeVector| (integer->char #x0295A))
; ⥛	Rightwards Harpoon With Barb Up From Bar
(char-name '|RightTeeVector| (integer->char #x0295B))
; ⥜	Upwards Harpoon With Barb Right From Bar
(char-name '|RightUpTeeVector| (integer->char #x0295C))
; ⥝	Downwards Harpoon With Barb Right From Bar
(char-name '|RightDownTeeVector| (integer->char #x0295D))
; ⥞	Leftwards Harpoon With Barb Down From Bar
(char-name '|DownLeftTeeVector| (integer->char #x0295E))
; ⥟	Rightwards Harpoon With Barb Down From Bar
(char-name '|DownRightTeeVector| (integer->char #x0295F))
; ⥠	Upwards Harpoon With Barb Left From Bar
(char-name '|LeftUpTeeVector| (integer->char #x02960))
; ⥡	Downwards Harpoon With Barb Left From Bar
(char-name '|LeftDownTeeVector| (integer->char #x02961))
; ⥢	Leftwards Harpoon With Barb Up Above Leftwards Harpoon With Barb Down
(char-name '|leftharpoonsupdown| (integer->char #x02962))
; ⥣	Upwards Harpoon With Barb Left Beside Upwards Harpoon With Barb Right
(char-name '|upharpoonsleftright| (integer->char #x02963))
; ⥤	Rightwards Harpoon With Barb Up Above Rightwards Harpoon With Barb Down
(char-name '|rightharpoonsupdown| (integer->char #x02964))
; ⥥	Downwards Harpoon With Barb Left Beside Downwards Harpoon With Barb Right
(char-name '|downharpoonsleftright| (integer->char #x02965))
; ⥦	Leftwards Harpoon With Barb Up Above Rightwards Harpoon With Barb Up
(char-name '|leftrightharpoonsup| (integer->char #x02966))
; ⥧	Leftwards Harpoon With Barb Down Above Rightwards Harpoon With Barb Down
(char-name '|leftrightharpoonsdown| (integer->char #x02967))
; ⥨	Rightwards Harpoon With Barb Up Above Leftwards Harpoon With Barb Up
(char-name '|rightleftharpoonsup| (integer->char #x02968))
; ⥩	Rightwards Harpoon With Barb Down Above Leftwards Harpoon With Barb Down
(char-name '|rightleftharpoonsdown| (integer->char #x02969))
; ⥪	Leftwards Harpoon With Barb Up Above Long Dash
(char-name '|leftharpoonupdash| (integer->char #x0296A))
; ⥫	Leftwards Harpoon With Barb Down Below Long Dash
(char-name '|dashleftharpoondown| (integer->char #x0296B))
; ⥬	Rightwards Harpoon With Barb Up Above Long Dash
(char-name '|rightharpoonupdash| (integer->char #x0296C))
; ⥭	Rightwards Harpoon With Barb Down Below Long Dash
(char-name '|dashrightharpoondown| (integer->char #x0296D))
; ⥮	Upwards Harpoon With Barb Left Beside Downwards Harpoon With Barb Right
(char-name '|UpEquilibrium| (integer->char #x0296E))
; ⥯	Downwards Harpoon With Barb Left Beside Upwards Harpoon With Barb Right
(char-name '|ReverseUpEquilibrium| (integer->char #x0296F))
; ⥰	Right Double Arrow With Rounded Head
(char-name '|RoundImplies| (integer->char #x02970))
; ⦀	Triple Vertical Bar Delimiter
(char-name '|Vvert| (integer->char #x02980))
; ⦆	Right White Parenthesis
(char-name '|Elroang| (integer->char #x02986))
; ⦙	Dotted Fence
(char-name '|ddfnc| (integer->char #x02999))
; ⦛	Measured Angle Opening Left
(char-name '|measuredangleleft| (integer->char #x0299B))
; ⦜	Right Angle Variant With Square
(char-name '|Angle| (integer->char #x0299C))
; ⦝	Measured Right Angle With Dot
(char-name '|rightanglemdot| (integer->char #x0299D))
; ⦞	Angle With S Inside
(char-name '|angles| (integer->char #x0299E))
; ⦟	Acute Angle
(char-name '|angdnr| (integer->char #x0299F))
; ⦠	Spherical Angle Opening Left
(char-name '|lpargt| (integer->char #x029A0))
; ⦡	Spherical Angle Opening Up
(char-name '|sphericalangleup| (integer->char #x029A1))
; ⦢	Turned Angle
(char-name '|turnangle| (integer->char #x029A2))
; ⦣	Reversed Angle
(char-name '|revangle| (integer->char #x029A3))
; ⦤	Angle With Underbar
(char-name '|angleubar| (integer->char #x029A4))
; ⦥	Reversed Angle With Underbar
(char-name '|revangleubar| (integer->char #x029A5))
; ⦦	Oblique Angle Opening Up
(char-name '|wideangledown| (integer->char #x029A6))
; ⦧	Oblique Angle Opening Down
(char-name '|wideangleup| (integer->char #x029A7))
; ⦨	Measured Angle With Open Arm Ending In Arrow Pointing Up And Right
(char-name '|measanglerutone| (integer->char #x029A8))
; ⦩	Measured Angle With Open Arm Ending In Arrow Pointing Up And Left
(char-name '|measanglelutonw| (integer->char #x029A9))
; ⦪	Measured Angle With Open Arm Ending In Arrow Pointing Down And Right
(char-name '|measanglerdtose| (integer->char #x029AA))
; ⦫	Measured Angle With Open Arm Ending In Arrow Pointing Down And Left
(char-name '|measangleldtosw| (integer->char #x029AB))
; ⦬	Measured Angle With Open Arm Ending In Arrow Pointing Right And Up
(char-name '|measangleurtone| (integer->char #x029AC))
; ⦭	Measured Angle With Open Arm Ending In Arrow Pointing Left And Up
(char-name '|measangleultonw| (integer->char #x029AD))
; ⦮	Measured Angle With Open Arm Ending In Arrow Pointing Right And Down
(char-name '|measangledrtose| (integer->char #x029AE))
; ⦯	Measured Angle With Open Arm Ending In Arrow Pointing Left And Down
(char-name '|measangledltosw| (integer->char #x029AF))
; ⦰	Reversed Empty Set
(char-name '|revemptyset| (integer->char #x029B0))
; ⦱	Empty Set With Overbar
(char-name '|emptysetobar| (integer->char #x029B1))
; ⦲	Empty Set With Small Circle Above
(char-name '|emptysetocirc| (integer->char #x029B2))
; ⦳	Empty Set With Right Arrow Above
(char-name '|emptysetoarr| (integer->char #x029B3))
; ⦴	Empty Set With Left Arrow Above
(char-name '|emptysetoarrl| (integer->char #x029B4))
; ⦷	Circled Parallel
(char-name '|circledparallel| (integer->char #x029B7))
; ⦸	Circled Reverse Solidus
(char-name '|obslash| (integer->char #x029B8))
; ⦼	Circled Anticlockwise-Rotated Division Sign
(char-name '|odotslashdot| (integer->char #x029BC))
; ⦾	Circled White Bullet
(char-name '|circledwhitebullet| (integer->char #x029BE))
; ⦿	Circled Bullet
(char-name '|circledbullet| (integer->char #x029BF))
; ⧀	Circled Less-Than
(char-name '|olessthan| (integer->char #x029C0))
; ⧁	Circled Greater-Than
(char-name '|ogreaterthan| (integer->char #x029C1))
; ⧄	Squared Rising Diagonal Slash
(char-name '|boxdiag| (integer->char #x029C4))
; ⧅	Squared Falling Diagonal Slash
(char-name '|boxbslash| (integer->char #x029C5))
; ⧆	Squared Asterisk
(char-name '|boxast| (integer->char #x029C6))
; ⧇	Squared Small Circle
(char-name '|boxcircle| (integer->char #x029C7))
; ⧊	Triangle With Dot Above
(char-name '|Lap| (integer->char #x029CA))
; ⧋	Triangle With Underbar
(char-name '|defas| (integer->char #x029CB))
; ⧏	Left Triangle Beside Vertical Bar
(char-name '|LeftTriangleBar| (integer->char #x029CF))
;(char-name '|NotLeftTriangleBar|  U+029CF + U+00338)			; ⧏̸	Left Triangle Beside Vertical Bar + Combining Long Solidus Overlay / Non-Spacing Long Slash Overlay
; ⧐	Vertical Bar Beside Right Triangle
(char-name '|RightTriangleBar| (integer->char #x029D0))
;(char-name '|NotRightTriangleBar|  U+029D0 + U+00338)			; ⧐̸	Vertical Bar Beside Right Triangle + Combining Long Solidus Overlay / Non-Spacing Long Slash Overlay
; ⧟	Double-Ended Multimap
(char-name '|dualmap| (integer->char #x029DF))
; ⧡	Increases As
(char-name '|lrtriangleeq| (integer->char #x029E1))
; ⧢	Shuffle Product
(char-name '|shuffle| (integer->char #x029E2))
; ⧣	Equals Sign And Slanted Parallel
(char-name '|eparsl| (integer->char #x029E3))
; ⧤	Equals Sign And Slanted Parallel With Tilde Above
(char-name '|smeparsl| (integer->char #x029E4))
; ⧥	Identical To And Slanted Parallel
(char-name '|eqvparsl| (integer->char #x029E5))
; ⧫	Black Lozenge
(char-name '|blacklozenge| (integer->char #x029EB))
; ⧴	Rule-Delayed
(char-name '|RuleDelayed| (integer->char #x029F4))
; ⧶	Solidus With Overbar
(char-name '|dsol| (integer->char #x029F6))
; ⧷	Reverse Solidus With Horizontal Stroke
(char-name '|rsolbar| (integer->char #x029F7))
; ⧺	Double Plus
(char-name '|doubleplus| (integer->char #x029FA))
; ⧻	Triple Plus
(char-name '|tripleplus| (integer->char #x029FB))
; ⨀	N-Ary Circled Dot Operator
(char-name '|bigodot| (integer->char #x02A00))
; ⨁	N-Ary Circled Plus Operator
(char-name '|bigoplus| (integer->char #x02A01))
; ⨂	N-Ary Circled Times Operator
(char-name '|bigotimes| (integer->char #x02A02))
; ⨃	N-Ary Union Operator With Dot
(char-name '|bigcupdot| (integer->char #x02A03))
; ⨄	N-Ary Union Operator With Plus
(char-name '|biguplus| (integer->char #x02A04))
; ⨅	N-Ary Square Intersection Operator
(char-name '|bigsqcap| (integer->char #x02A05))
; ⨆	N-Ary Square Union Operator
(char-name '|bigsqcup| (integer->char #x02A06))
; ⨇	Two Logical And Operator
(char-name '|conjquant| (integer->char #x02A07))
; ⨈	Two Logical Or Operator
(char-name '|disjquant| (integer->char #x02A08))
; ⨉	N-Ary Times Operator
(char-name '|bigtimes| (integer->char #x02A09))
; ⨊	Modulo Two Sum
(char-name '|modtwosum| (integer->char #x02A0A))
; ⨋	Summation With Integral
(char-name '|sumint| (integer->char #x02A0B))
; ⨌	Quadruple Integral Operator
(char-name '|iiiint| (integer->char #x02A0C))
; ⨍	Finite Part Integral
(char-name '|intbar| (integer->char #x02A0D))
; ⨎	Integral With Double Stroke
(char-name '|intBar| (integer->char #x02A0E))
; ⨏	Integral Average With Slash
(char-name '|clockoint| (integer->char #x02A0F))
; ⨐	Circulation Function
(char-name '|cirfnint| (integer->char #x02A10))
; ⨑	Anticlockwise Integration
(char-name '|awint| (integer->char #x02A11))
; ⨒	Line Integration With Rectangular Path Around Pole
(char-name '|rppolint| (integer->char #x02A12))
; ⨓	Line Integration With Semicircular Path Around Pole
(char-name '|scpolint| (integer->char #x02A13))
; ⨔	Line Integration Not Including The Pole
(char-name '|npolint| (integer->char #x02A14))
; ⨕	Integral Around A Point Operator
(char-name '|pointint| (integer->char #x02A15))
; ⨖	Quaternion Integral Operator
(char-name '|sqrint| (integer->char #x02A16))
; ⨘	Integral With Times Sign
(char-name '|intx| (integer->char #x02A18))
; ⨙	Integral With Intersection
(char-name '|intcap| (integer->char #x02A19))
; ⨚	Integral With Union
(char-name '|intcup| (integer->char #x02A1A))
; ⨛	Integral With Overbar
(char-name '|upint| (integer->char #x02A1B))
; ⨜	Integral With Underbar
(char-name '|lowint| (integer->char #x02A1C))
; ⨝	Join
(char-name '|Join| (integer->char #x02A1D))
; ⨝	Join
(char-name '|join| (integer->char #x02A1D))
; ⨟	Z Notation Schema Composition
(char-name '|bbsemi| (integer->char #x02A1F))
; ⨢	Plus Sign With Small Circle Above
(char-name '|ringplus| (integer->char #x02A22))
; ⨣	Plus Sign With Circumflex Accent Above
(char-name '|plushat| (integer->char #x02A23))
; ⨤	Plus Sign With Tilde Above
(char-name '|simplus| (integer->char #x02A24))
; ⨥	Plus Sign With Dot Below
(char-name '|plusdot| (integer->char #x02A25))
; ⨦	Plus Sign With Tilde Below
(char-name '|plussim| (integer->char #x02A26))
; ⨧	Plus Sign With Subscript Two
(char-name '|plussubtwo| (integer->char #x02A27))
; ⨨	Plus Sign With Black Triangle
(char-name '|plustrif| (integer->char #x02A28))
; ⨩	Minus Sign With Comma Above
(char-name '|commaminus| (integer->char #x02A29))
; ⨪	Minus Sign With Dot Below
(char-name '|minusdot| (integer->char #x02A2A))
; ⨫	Minus Sign With Falling Dots
(char-name '|minusfdots| (integer->char #x02A2B))
; ⨬	Minus Sign With Rising Dots
(char-name '|minusrdots| (integer->char #x02A2C))
; ⨭	Plus Sign In Left Half Circle
(char-name '|opluslhrim| (integer->char #x02A2D))
; ⨮	Plus Sign In Right Half Circle
(char-name '|oplusrhrim| (integer->char #x02A2E))
; ⨯	Vector Or Cross Product
(char-name '|Times| (integer->char #x02A2F))
; ⨰	Multiplication Sign With Dot Above
(char-name '|dottimes| (integer->char #x02A30))
; ⨱	Multiplication Sign With Underbar
(char-name '|timesbar| (integer->char #x02A31))
; ⨲	Semidirect Product With Bottom Closed
(char-name '|btimes| (integer->char #x02A32))
; ⨳	Smash Product
(char-name '|smashtimes| (integer->char #x02A33))
; ⨴	Multiplication Sign In Left Half Circle
(char-name '|otimeslhrim| (integer->char #x02A34))
; ⨵	Multiplication Sign In Right Half Circle
(char-name '|otimesrhrim| (integer->char #x02A35))
; ⨶	Circled Multiplication Sign With Circumflex Accent
(char-name '|otimeshat| (integer->char #x02A36))
; ⨷	Multiplication Sign In Double Circle
(char-name '|Otimes| (integer->char #x02A37))
; ⨸	Circled Division Sign
(char-name '|odiv| (integer->char #x02A38))
; ⨹	Plus Sign In Triangle
(char-name '|triangleplus| (integer->char #x02A39))
; ⨺	Minus Sign In Triangle
(char-name '|triangleminus| (integer->char #x02A3A))
; ⨻	Multiplication Sign In Triangle
(char-name '|triangletimes| (integer->char #x02A3B))
; ⨼	Interior Product
(char-name '|intprod| (integer->char #x02A3C))
; ⨽	Righthand Interior Product
(char-name '|intprodr| (integer->char #x02A3D))
; ⨿	Amalgamation Or Coproduct
(char-name '|amalg| (integer->char #x02A3F))
; ⩀	Intersection With Dot
(char-name '|capdot| (integer->char #x02A40))
; ⩁	Union With Minus Sign
(char-name '|uminus| (integer->char #x02A41))
; ⩂	Union With Overbar
(char-name '|barcup| (integer->char #x02A42))
; ⩃	Intersection With Overbar
(char-name '|barcap| (integer->char #x02A43))
; ⩄	Intersection With Logical And
(char-name '|capwedge| (integer->char #x02A44))
; ⩅	Union With Logical Or
(char-name '|cupvee| (integer->char #x02A45))
; ⩊	Union Beside And Joined With Union
(char-name '|twocups| (integer->char #x02A4A))
; ⩋	Intersection Beside And Joined With Intersection
(char-name '|twocaps| (integer->char #x02A4B))
; ⩌	Closed Union With Serifs
(char-name '|closedvarcup| (integer->char #x02A4C))
; ⩍	Closed Intersection With Serifs
(char-name '|closedvarcap| (integer->char #x02A4D))
; ⩎	Double Square Intersection
(char-name '|Sqcap| (integer->char #x02A4E))
; ⩏	Double Square Union
(char-name '|Sqcup| (integer->char #x02A4F))
; ⩐	Closed Union With Serifs And Smash Product
(char-name '|closedvarcupsmashprod| (integer->char #x02A50))
; ⩑	Logical And With Dot Above
(char-name '|wedgeodot| (integer->char #x02A51))
; ⩒	Logical Or With Dot Above
(char-name '|veeodot| (integer->char #x02A52))
; ⩓	Double Logical And
(char-name '|And| (integer->char #x02A53))
; ⩔	Double Logical Or
(char-name '|Or| (integer->char #x02A54))
; ⩕	Two Intersecting Logical And
(char-name '|wedgeonwedge| (integer->char #x02A55))
; ⩖	Two Intersecting Logical Or
(char-name '|ElOr| (integer->char #x02A56))
; ⩗	Sloping Large Or
(char-name '|bigslopedvee| (integer->char #x02A57))
; ⩘	Sloping Large And
(char-name '|bigslopedwedge| (integer->char #x02A58))
; ⩚	Logical And With Middle Stem
(char-name '|wedgemidvert| (integer->char #x02A5A))
; ⩛	Logical Or With Middle Stem
(char-name '|veemidvert| (integer->char #x02A5B))
; ⩜	Logical And With Horizontal Dash
(char-name '|midbarwedge| (integer->char #x02A5C))
; ⩝	Logical Or With Horizontal Dash
(char-name '|midbarvee| (integer->char #x02A5D))
; ⩞	Logical And With Double Overbar
(char-name '|perspcorrespond| (integer->char #x02A5E))
; ⩟	Logical And With Underbar
(char-name '|minhat| (integer->char #x02A5F))
; ⩠	Logical And With Double Underbar
(char-name '|wedgedoublebar| (integer->char #x02A60))
; ⩡	Small Vee With Underbar
(char-name '|varveebar| (integer->char #x02A61))
; ⩢	Logical Or With Double Overbar
(char-name '|doublebarvee| (integer->char #x02A62))
; ⩣	Logical Or With Double Underbar
(char-name '|veedoublebar| (integer->char #x02A63))
; ⩦	Equals Sign With Dot Below
(char-name '|eqdot| (integer->char #x02A66))
; ⩧	Identical With Dot Above
(char-name '|dotequiv| (integer->char #x02A67))
; ⩪	Tilde Operator With Dot Above
(char-name '|dotsim| (integer->char #x02A6A))
; ⩫	Tilde Operator With Rising Dots
(char-name '|simrdots| (integer->char #x02A6B))
; ⩬	Similar Minus Similar
(char-name '|simminussim| (integer->char #x02A6C))
; ⩭	Congruent With Dot Above
(char-name '|congdot| (integer->char #x02A6D))
; ⩮	Equals With Asterisk
(char-name '|asteq| (integer->char #x02A6E))
; ⩯	Almost Equal To With Circumflex Accent
(char-name '|hatapprox| (integer->char #x02A6F))
; ⩰	Approximately Equal Or Equal To
(char-name '|approxeqq| (integer->char #x02A70))
; ⩱	Equals Sign Above Plus Sign
(char-name '|eqqplus| (integer->char #x02A71))
; ⩲	Plus Sign Above Equals Sign
(char-name '|pluseqq| (integer->char #x02A72))
; ⩳	Equals Sign Above Tilde Operator
(char-name '|eqqsim| (integer->char #x02A73))
; ⩴	Double Colon Equal
(char-name '|Coloneq| (integer->char #x02A74))
; ⩵	Two Consecutive Equals Signs
(char-name '|Equal| (integer->char #x02A75))
; ⩶	Three Consecutive Equals Signs
(char-name '|eqeqeq| (integer->char #x02A76))
; ⩷	Equals Sign With Two Dots Above And Two Dots Below
(char-name '|ddotseq| (integer->char #x02A77))
; ⩸	Equivalent With Four Dots Above
(char-name '|equivDD| (integer->char #x02A78))
; ⩹	Less-Than With Circle Inside
(char-name '|ltcir| (integer->char #x02A79))
; ⩺	Greater-Than With Circle Inside
(char-name '|gtcir| (integer->char #x02A7A))
; ⩻	Less-Than With Question Mark Above
(char-name '|ltquest| (integer->char #x02A7B))
; ⩼	Greater-Than With Question Mark Above
(char-name '|gtquest| (integer->char #x02A7C))
; ⩽	Less-Than Or Slanted Equal To
(char-name '|leqslant| (integer->char #x02A7D))
;(char-name '|nleqslant|  U+02A7D + U+00338)			; ⩽̸	Less-Than Or Slanted Equal To + Combining Long Solidus Overlay / Non-Spacing Long Slash Overlay
; ⩾	Greater-Than Or Slanted Equal To
(char-name '|geqslant| (integer->char #x02A7E))
;(char-name '|ngeqslant|  U+02A7E + U+00338)			; ⩾̸	Greater-Than Or Slanted Equal To + Combining Long Solidus Overlay / Non-Spacing Long Slash Overlay
; ⩿	Less-Than Or Slanted Equal To With Dot Inside
(char-name '|lesdot| (integer->char #x02A7F))
; ⪀	Greater-Than Or Slanted Equal To With Dot Inside
(char-name '|gesdot| (integer->char #x02A80))
; ⪁	Less-Than Or Slanted Equal To With Dot Above
(char-name '|lesdoto| (integer->char #x02A81))
; ⪂	Greater-Than Or Slanted Equal To With Dot Above
(char-name '|gesdoto| (integer->char #x02A82))
; ⪃	Less-Than Or Slanted Equal To With Dot Above Right
(char-name '|lesdotor| (integer->char #x02A83))
; ⪄	Greater-Than Or Slanted Equal To With Dot Above Left
(char-name '|gesdotol| (integer->char #x02A84))
; ⪅	Less-Than Or Approximate
(char-name '|lessapprox| (integer->char #x02A85))
; ⪆	Greater-Than Or Approximate
(char-name '|gtrapprox| (integer->char #x02A86))
; ⪇	Less-Than And Single-Line Not Equal To
(char-name '|lneq| (integer->char #x02A87))
; ⪈	Greater-Than And Single-Line Not Equal To
(char-name '|gneq| (integer->char #x02A88))
; ⪉	Less-Than And Not Approximate
(char-name '|lnapprox| (integer->char #x02A89))
; ⪊	Greater-Than And Not Approximate
(char-name '|gnapprox| (integer->char #x02A8A))
; ⪋	Less-Than Above Double-Line Equal Above Greater-Than
(char-name '|lesseqqgtr| (integer->char #x02A8B))
; ⪌	Greater-Than Above Double-Line Equal Above Less-Than
(char-name '|gtreqqless| (integer->char #x02A8C))
; ⪍	Less-Than Above Similar Or Equal
(char-name '|lsime| (integer->char #x02A8D))
; ⪎	Greater-Than Above Similar Or Equal
(char-name '|gsime| (integer->char #x02A8E))
; ⪏	Less-Than Above Similar Above Greater-Than
(char-name '|lsimg| (integer->char #x02A8F))
; ⪐	Greater-Than Above Similar Above Less-Than
(char-name '|gsiml| (integer->char #x02A90))
; ⪑	Less-Than Above Greater-Than Above Double-Line Equal
(char-name '|lgE| (integer->char #x02A91))
; ⪒	Greater-Than Above Less-Than Above Double-Line Equal
(char-name '|glE| (integer->char #x02A92))
; ⪓	Less-Than Above Slanted Equal Above Greater-Than Above Slanted Equal
(char-name '|lesges| (integer->char #x02A93))
; ⪔	Greater-Than Above Slanted Equal Above Less-Than Above Slanted Equal
(char-name '|gesles| (integer->char #x02A94))
; ⪕	Slanted Equal To Or Less-Than
(char-name '|eqslantless| (integer->char #x02A95))
; ⪖	Slanted Equal To Or Greater-Than
(char-name '|eqslantgtr| (integer->char #x02A96))
; ⪗	Slanted Equal To Or Less-Than With Dot Inside
(char-name '|elsdot| (integer->char #x02A97))
; ⪘	Slanted Equal To Or Greater-Than With Dot Inside
(char-name '|egsdot| (integer->char #x02A98))
; ⪙	Double-Line Equal To Or Less-Than
(char-name '|eqqless| (integer->char #x02A99))
; ⪚	Double-Line Equal To Or Greater-Than
(char-name '|eqqgtr| (integer->char #x02A9A))
; ⪛	Double-Line Slanted Equal To Or Less-Than
(char-name '|eqqslantless| (integer->char #x02A9B))
; ⪜	Double-Line Slanted Equal To Or Greater-Than
(char-name '|eqqslantgtr| (integer->char #x02A9C))
; ⪝	Similar Or Less-Than
(char-name '|simless| (integer->char #x02A9D))
; ⪞	Similar Or Greater-Than
(char-name '|simgtr| (integer->char #x02A9E))
; ⪟	Similar Above Less-Than Above Equals Sign
(char-name '|simlE| (integer->char #x02A9F))
; ⪠	Similar Above Greater-Than Above Equals Sign
(char-name '|simgE| (integer->char #x02AA0))
; ⪡	Double Nested Less-Than
(char-name '|NestedLessLess| (integer->char #x02AA1))
;(char-name '|NotNestedLessLess|  U+02AA1 + U+00338)			; ⪡̸	Double Nested Less-Than + Combining Long Solidus Overlay / Non-Spacing Long Slash Overlay
; ⪢	Double Nested Greater-Than
(char-name '|NestedGreaterGreater| (integer->char #x02AA2))
;(char-name '|NotNestedGreaterGreater|  U+02AA2 + U+00338)			; ⪢̸	Double Nested Greater-Than + Combining Long Solidus Overlay / Non-Spacing Long Slash Overlay
; ⪣	Double Nested Less-Than With Underbar
(char-name '|partialmeetcontraction| (integer->char #x02AA3))
; ⪤	Greater-Than Overlapping Less-Than
(char-name '|glj| (integer->char #x02AA4))
; ⪥	Greater-Than Beside Less-Than
(char-name '|gla| (integer->char #x02AA5))
; ⪦	Less-Than Closed By Curve
(char-name '|ltcc| (integer->char #x02AA6))
; ⪧	Greater-Than Closed By Curve
(char-name '|gtcc| (integer->char #x02AA7))
; ⪨	Less-Than Closed By Curve Above Slanted Equal
(char-name '|lescc| (integer->char #x02AA8))
; ⪩	Greater-Than Closed By Curve Above Slanted Equal
(char-name '|gescc| (integer->char #x02AA9))
; ⪪	Smaller Than
(char-name '|smt| (integer->char #x02AAA))
; ⪫	Larger Than
(char-name '|lat| (integer->char #x02AAB))
; ⪬	Smaller Than Or Equal To
(char-name '|smte| (integer->char #x02AAC))
; ⪭	Larger Than Or Equal To
(char-name '|late| (integer->char #x02AAD))
; ⪮	Equals Sign With Bumpy Above
(char-name '|bumpeqq| (integer->char #x02AAE))
; ⪯	Precedes Above Single-Line Equals Sign
(char-name '|preceq| (integer->char #x02AAF))
;(char-name '|npreceq|  U+02AAF + U+00338)			; ⪯̸	Precedes Above Single-Line Equals Sign + Combining Long Solidus Overlay / Non-Spacing Long Slash Overlay
; ⪰	Succeeds Above Single-Line Equals Sign
(char-name '|succeq| (integer->char #x02AB0))
;(char-name '|nsucceq|  U+02AB0 + U+00338)			; ⪰̸	Succeeds Above Single-Line Equals Sign + Combining Long Solidus Overlay / Non-Spacing Long Slash Overlay
; ⪱	Precedes Above Single-Line Not Equal To
(char-name '|precneq| (integer->char #x02AB1))
; ⪲	Succeeds Above Single-Line Not Equal To
(char-name '|succneq| (integer->char #x02AB2))
; ⪳	Precedes Above Equals Sign
(char-name '|preceqq| (integer->char #x02AB3))
; ⪴	Succeeds Above Equals Sign
(char-name '|succeqq| (integer->char #x02AB4))
; ⪵	Precedes Above Not Equal To
(char-name '|precneqq| (integer->char #x02AB5))
; ⪶	Succeeds Above Not Equal To
(char-name '|succneqq| (integer->char #x02AB6))
; ⪷	Precedes Above Almost Equal To
(char-name '|precapprox| (integer->char #x02AB7))
; ⪸	Succeeds Above Almost Equal To
(char-name '|succapprox| (integer->char #x02AB8))
; ⪹	Precedes Above Not Almost Equal To
(char-name '|precnapprox| (integer->char #x02AB9))
; ⪺	Succeeds Above Not Almost Equal To
(char-name '|succnapprox| (integer->char #x02ABA))
; ⪻	Double Precedes
(char-name '|Prec| (integer->char #x02ABB))
; ⪼	Double Succeeds
(char-name '|Succ| (integer->char #x02ABC))
; ⪽	Subset With Dot
(char-name '|subsetdot| (integer->char #x02ABD))
; ⪾	Superset With Dot
(char-name '|supsetdot| (integer->char #x02ABE))
; ⪿	Subset With Plus Sign Below
(char-name '|subsetplus| (integer->char #x02ABF))
; ⫀	Superset With Plus Sign Below
(char-name '|supsetplus| (integer->char #x02AC0))
; ⫁	Subset With Multiplication Sign Below
(char-name '|submult| (integer->char #x02AC1))
; ⫂	Superset With Multiplication Sign Below
(char-name '|supmult| (integer->char #x02AC2))
; ⫃	Subset Of Or Equal To With Dot Above
(char-name '|subedot| (integer->char #x02AC3))
; ⫄	Superset Of Or Equal To With Dot Above
(char-name '|supedot| (integer->char #x02AC4))
; ⫅	Subset Of Above Equals Sign
(char-name '|subseteqq| (integer->char #x02AC5))
;(char-name '|nsubseteqq|  U+02AC5 + U+00338)			; ⫅̸	Subset Of Above Equals Sign + Combining Long Solidus Overlay / Non-Spacing Long Slash Overlay
; ⫆	Superset Of Above Equals Sign
(char-name '|supseteqq| (integer->char #x02AC6))
;(char-name '|nsupseteqq|  U+02AC6 + U+00338)			; ⫆̸	Superset Of Above Equals Sign + Combining Long Solidus Overlay / Non-Spacing Long Slash Overlay
; ⫇	Subset Of Above Tilde Operator
(char-name '|subsim| (integer->char #x02AC7))
; ⫈	Superset Of Above Tilde Operator
(char-name '|supsim| (integer->char #x02AC8))
; ⫉	Subset Of Above Almost Equal To
(char-name '|subsetapprox| (integer->char #x02AC9))
; ⫊	Superset Of Above Almost Equal To
(char-name '|supsetapprox| (integer->char #x02ACA))
; ⫋	Subset Of Above Not Equal To
(char-name '|subsetneqq| (integer->char #x02ACB))
; ⫌	Superset Of Above Not Equal To
(char-name '|supsetneqq| (integer->char #x02ACC))
; ⫍	Square Left Open Box Operator
(char-name '|lsqhook| (integer->char #x02ACD))
; ⫎	Square Right Open Box Operator
(char-name '|rsqhook| (integer->char #x02ACE))
; ⫏	Closed Subset
(char-name '|csub| (integer->char #x02ACF))
; ⫐	Closed Superset
(char-name '|csup| (integer->char #x02AD0))
; ⫑	Closed Subset Or Equal To
(char-name '|csube| (integer->char #x02AD1))
; ⫒	Closed Superset Or Equal To
(char-name '|csupe| (integer->char #x02AD2))
; ⫓	Subset Above Superset
(char-name '|subsup| (integer->char #x02AD3))
; ⫔	Superset Above Subset
(char-name '|supsub| (integer->char #x02AD4))
; ⫕	Subset Above Subset
(char-name '|subsub| (integer->char #x02AD5))
; ⫖	Superset Above Superset
(char-name '|supsup| (integer->char #x02AD6))
; ⫗	Superset Beside Subset
(char-name '|suphsub| (integer->char #x02AD7))
; ⫘	Superset Beside And Joined By Dash With Subset
(char-name '|supdsub| (integer->char #x02AD8))
; ⫙	Element Of Opening Downwards
(char-name '|forkv| (integer->char #x02AD9))
; ⫛	Transversal Intersection
(char-name '|mlcp| (integer->char #x02ADB))
; ⫝̸	Forking
(char-name '|forks| (integer->char #x02ADC))
; ⫝	Nonforking
(char-name '|forksnot| (integer->char #x02ADD))
; ⫣	Double Vertical Bar Left Turnstile
(char-name '|dashV| (integer->char #x02AE3))
; ⫤	Vertical Bar Double Left Turnstile
(char-name '|Dashv| (integer->char #x02AE4))
; ⫴	Triple Vertical Bar Binary Relation
(char-name '|interleave| (integer->char #x02AF4))
; ⫶	Triple Colon Operator
(char-name '|tdcol| (integer->char #x02AF6))
; ⫷	Triple Nested Less-Than
(char-name '|lllnest| (integer->char #x02AF7))
; ⫸	Triple Nested Greater-Than
(char-name '|gggnest| (integer->char #x02AF8))
; ⫹	Double-Line Slanted Less-Than Or Equal To
(char-name '|leqqslant| (integer->char #x02AF9))
; ⫺	Double-Line Slanted Greater-Than Or Equal To
(char-name '|geqqslant| (integer->char #x02AFA))
; ⬅	Leftwards Black Arrow
(char-name '|:arrow_left:| (integer->char #x02B05))
; ⬆	Upwards Black Arrow
(char-name '|:arrow_up:| (integer->char #x02B06))
; ⬇	Downwards Black Arrow
(char-name '|:arrow_down:| (integer->char #x02B07))
; ⬒	Square With Top Half Black
(char-name '|squaretopblack| (integer->char #x02B12))
; ⬓	Square With Bottom Half Black
(char-name '|squarebotblack| (integer->char #x02B13))
; ⬔	Square With Upper Right Diagonal Half Black
(char-name '|squareurblack| (integer->char #x02B14))
; ⬕	Square With Lower Left Diagonal Half Black
(char-name '|squarellblack| (integer->char #x02B15))
; ⬖	Diamond With Left Half Black
(char-name '|diamondleftblack| (integer->char #x02B16))
; ⬗	Diamond With Right Half Black
(char-name '|diamondrightblack| (integer->char #x02B17))
; ⬘	Diamond With Top Half Black
(char-name '|diamondtopblack| (integer->char #x02B18))
; ⬙	Diamond With Bottom Half Black
(char-name '|diamondbotblack| (integer->char #x02B19))
; ⬚	Dotted Square
(char-name '|dottedsquare| (integer->char #x02B1A))
; ⬛	Black Large Square
(char-name '|lgblksquare| (integer->char #x02B1B))
; ⬛	Black Large Square
(char-name '|:black_large_square:| (integer->char #x02B1B))
; ⬜	White Large Square
(char-name '|lgwhtsquare| (integer->char #x02B1C))
; ⬜	White Large Square
(char-name '|:white_large_square:| (integer->char #x02B1C))
; ⬝	Black Very Small Square
(char-name '|vysmblksquare| (integer->char #x02B1D))
; ⬞	White Very Small Square
(char-name '|vysmwhtsquare| (integer->char #x02B1E))
; ⬟	Black Pentagon
(char-name '|pentagonblack| (integer->char #x02B1F))
; ⬠	White Pentagon
(char-name '|pentagon| (integer->char #x02B20))
; ⬡	White Hexagon
(char-name '|varhexagon| (integer->char #x02B21))
; ⬢	Black Hexagon
(char-name '|varhexagonblack| (integer->char #x02B22))
; ⬣	Horizontal Black Hexagon
(char-name '|hexagonblack| (integer->char #x02B23))
; ⬤	Black Large Circle
(char-name '|lgblkcircle| (integer->char #x02B24))
; ⬥	Black Medium Diamond
(char-name '|mdblkdiamond| (integer->char #x02B25))
; ⬦	White Medium Diamond
(char-name '|mdwhtdiamond| (integer->char #x02B26))
; ⬧	Black Medium Lozenge
(char-name '|mdblklozenge| (integer->char #x02B27))
; ⬨	White Medium Lozenge
(char-name '|mdwhtlozenge| (integer->char #x02B28))
; ⬩	Black Small Diamond
(char-name '|smblkdiamond| (integer->char #x02B29))
; ⬪	Black Small Lozenge
(char-name '|smblklozenge| (integer->char #x02B2A))
; ⬫	White Small Lozenge
(char-name '|smwhtlozenge| (integer->char #x02B2B))
; ⬬	Black Horizontal Ellipse
(char-name '|blkhorzoval| (integer->char #x02B2C))
; ⬭	White Horizontal Ellipse
(char-name '|whthorzoval| (integer->char #x02B2D))
; ⬮	Black Vertical Ellipse
(char-name '|blkvertoval| (integer->char #x02B2E))
; ⬯	White Vertical Ellipse
(char-name '|whtvertoval| (integer->char #x02B2F))
; ⬰	Left Arrow With Small Circle
(char-name '|circleonleftarrow| (integer->char #x02B30))
; ⬱	Three Leftwards Arrows
(char-name '|leftthreearrows| (integer->char #x02B31))
; ⬲	Left Arrow With Circled Plus
(char-name '|leftarrowonoplus| (integer->char #x02B32))
; ⬳	Long Leftwards Squiggle Arrow
(char-name '|longleftsquigarrow| (integer->char #x02B33))
; ⬴	Leftwards Two-Headed Arrow With Vertical Stroke
(char-name '|nvtwoheadleftarrow| (integer->char #x02B34))
; ⬵	Leftwards Two-Headed Arrow With Double Vertical Stroke
(char-name '|nVtwoheadleftarrow| (integer->char #x02B35))
; ⬶	Leftwards Two-Headed Arrow From Bar
(char-name '|twoheadmapsfrom| (integer->char #x02B36))
; ⬷	Leftwards Two-Headed Triple Dash Arrow
(char-name '|twoheadleftdbkarrow| (integer->char #x02B37))
; ⬸	Leftwards Arrow With Dotted Stem
(char-name '|leftdotarrow| (integer->char #x02B38))
; ⬹	Leftwards Arrow With Tail With Vertical Stroke
(char-name '|nvleftarrowtail| (integer->char #x02B39))
; ⬺	Leftwards Arrow With Tail With Double Vertical Stroke
(char-name '|nVleftarrowtail| (integer->char #x02B3A))
; ⬻	Leftwards Two-Headed Arrow With Tail
(char-name '|twoheadleftarrowtail| (integer->char #x02B3B))
; ⬼	Leftwards Two-Headed Arrow With Tail With Vertical Stroke
(char-name '|nvtwoheadleftarrowtail| (integer->char #x02B3C))
; ⬽	Leftwards Two-Headed Arrow With Tail With Double Vertical Stroke
(char-name '|nVtwoheadleftarrowtail| (integer->char #x02B3D))
; ⬾	Leftwards Arrow Through X
(char-name '|leftarrowx| (integer->char #x02B3E))
; ⬿	Wave Arrow Pointing Directly Left
(char-name '|leftcurvedarrow| (integer->char #x02B3F))
; ⭀	Equals Sign Above Leftwards Arrow
(char-name '|equalleftarrow| (integer->char #x02B40))
; ⭁	Reverse Tilde Operator Above Leftwards Arrow
(char-name '|bsimilarleftarrow| (integer->char #x02B41))
; ⭂	Leftwards Arrow Above Reverse Almost Equal To
(char-name '|leftarrowbackapprox| (integer->char #x02B42))
; ⭃	Rightwards Arrow Through Greater-Than
(char-name '|rightarrowgtr| (integer->char #x02B43))
; ⭄	Rightwards Arrow Through Superset
(char-name '|rightarrowsupset| (integer->char #x02B44))
; ⭅	Leftwards Quadruple Arrow
(char-name '|LLeftarrow| (integer->char #x02B45))
; ⭆	Rightwards Quadruple Arrow
(char-name '|RRightarrow| (integer->char #x02B46))
; ⭇	Reverse Tilde Operator Above Rightwards Arrow
(char-name '|bsimilarrightarrow| (integer->char #x02B47))
; ⭈	Rightwards Arrow Above Reverse Almost Equal To
(char-name '|rightarrowbackapprox| (integer->char #x02B48))
; ⭉	Tilde Operator Above Leftwards Arrow
(char-name '|similarleftarrow| (integer->char #x02B49))
; ⭊	Leftwards Arrow Above Almost Equal To
(char-name '|leftarrowapprox| (integer->char #x02B4A))
; ⭋	Leftwards Arrow Above Reverse Tilde Operator
(char-name '|leftarrowbsimilar| (integer->char #x02B4B))
; ⭌	Rightwards Arrow Above Reverse Tilde Operator
(char-name '|rightarrowbsimilar| (integer->char #x02B4C))
; ⭐	White Medium Star
(char-name '|medwhitestar| (integer->char #x02B50))
; ⭐	White Medium Star
(char-name '|:star:| (integer->char #x02B50))
; ⭑	Black Small Star
(char-name '|medblackstar| (integer->char #x02B51))
; ⭒	White Small Star
(char-name '|smwhitestar| (integer->char #x02B52))
; ⭓	Black Right-Pointing Pentagon
(char-name '|rightpentagonblack| (integer->char #x02B53))
; ⭔	White Right-Pointing Pentagon
(char-name '|rightpentagon| (integer->char #x02B54))
; ⭕	Heavy Large Circle
(char-name '|:o:| (integer->char #x02B55))
; ⱼ	Latin Subscript Small Letter J
(char-name '|_j| (integer->char #x02C7C))
; ⱽ	Modifier Letter Capital V
(char-name '|^V| (integer->char #x02C7D))
; 〒	Postal Mark
(char-name '|postalmark| (integer->char #x03012))
; 〰	Wavy Dash
(char-name '|:wavy_dash:| (integer->char #x03030))
; 〽	Part Alternation Mark
(char-name '|:part_alternation_mark:| (integer->char #x0303D))
; ㊗	Circled Ideograph Congratulation
(char-name '|:congratulations:| (integer->char #x03297))
; ㊙	Circled Ideograph Secret
(char-name '|:secret:| (integer->char #x03299))
; 𝐀	Mathematical Bold Capital A
(char-name '|bfA| (integer->char #x1D400))
; 𝐁	Mathematical Bold Capital B
(char-name '|bfB| (integer->char #x1D401))
; 𝐂	Mathematical Bold Capital C
(char-name '|bfC| (integer->char #x1D402))
; 𝐃	Mathematical Bold Capital D
(char-name '|bfD| (integer->char #x1D403))
; 𝐄	Mathematical Bold Capital E
(char-name '|bfE| (integer->char #x1D404))
; 𝐅	Mathematical Bold Capital F
(char-name '|bfF| (integer->char #x1D405))
; 𝐆	Mathematical Bold Capital G
(char-name '|bfG| (integer->char #x1D406))
; 𝐇	Mathematical Bold Capital H
(char-name '|bfH| (integer->char #x1D407))
; 𝐈	Mathematical Bold Capital I
(char-name '|bfI| (integer->char #x1D408))
; 𝐉	Mathematical Bold Capital J
(char-name '|bfJ| (integer->char #x1D409))
; 𝐊	Mathematical Bold Capital K
(char-name '|bfK| (integer->char #x1D40A))
; 𝐋	Mathematical Bold Capital L
(char-name '|bfL| (integer->char #x1D40B))
; 𝐌	Mathematical Bold Capital M
(char-name '|bfM| (integer->char #x1D40C))
; 𝐍	Mathematical Bold Capital N
(char-name '|bfN| (integer->char #x1D40D))
; 𝐎	Mathematical Bold Capital O
(char-name '|bfO| (integer->char #x1D40E))
; 𝐏	Mathematical Bold Capital P
(char-name '|bfP| (integer->char #x1D40F))
; 𝐐	Mathematical Bold Capital Q
(char-name '|bfQ| (integer->char #x1D410))
; 𝐑	Mathematical Bold Capital R
(char-name '|bfR| (integer->char #x1D411))
; 𝐒	Mathematical Bold Capital S
(char-name '|bfS| (integer->char #x1D412))
; 𝐓	Mathematical Bold Capital T
(char-name '|bfT| (integer->char #x1D413))
; 𝐔	Mathematical Bold Capital U
(char-name '|bfU| (integer->char #x1D414))
; 𝐕	Mathematical Bold Capital V
(char-name '|bfV| (integer->char #x1D415))
; 𝐖	Mathematical Bold Capital W
(char-name '|bfW| (integer->char #x1D416))
; 𝐗	Mathematical Bold Capital X
(char-name '|bfX| (integer->char #x1D417))
; 𝐘	Mathematical Bold Capital Y
(char-name '|bfY| (integer->char #x1D418))
; 𝐙	Mathematical Bold Capital Z
(char-name '|bfZ| (integer->char #x1D419))
; 𝐚	Mathematical Bold Small A
(char-name '|bfa| (integer->char #x1D41A))
; 𝐛	Mathematical Bold Small B
(char-name '|bfb| (integer->char #x1D41B))
; 𝐜	Mathematical Bold Small C
(char-name '|bfc| (integer->char #x1D41C))
; 𝐝	Mathematical Bold Small D
(char-name '|bfd| (integer->char #x1D41D))
; 𝐞	Mathematical Bold Small E
(char-name '|bfe| (integer->char #x1D41E))
; 𝐟	Mathematical Bold Small F
(char-name '|bff| (integer->char #x1D41F))
; 𝐠	Mathematical Bold Small G
(char-name '|bfg| (integer->char #x1D420))
; 𝐡	Mathematical Bold Small H
(char-name '|bfh| (integer->char #x1D421))
; 𝐢	Mathematical Bold Small I
(char-name '|bfi| (integer->char #x1D422))
; 𝐣	Mathematical Bold Small J
(char-name '|bfj| (integer->char #x1D423))
; 𝐤	Mathematical Bold Small K
(char-name '|bfk| (integer->char #x1D424))
; 𝐥	Mathematical Bold Small L
(char-name '|bfl| (integer->char #x1D425))
; 𝐦	Mathematical Bold Small M
(char-name '|bfm| (integer->char #x1D426))
; 𝐧	Mathematical Bold Small N
(char-name '|bfn| (integer->char #x1D427))
; 𝐨	Mathematical Bold Small O
(char-name '|bfo| (integer->char #x1D428))
; 𝐩	Mathematical Bold Small P
(char-name '|bfp| (integer->char #x1D429))
; 𝐪	Mathematical Bold Small Q
(char-name '|bfq| (integer->char #x1D42A))
; 𝐫	Mathematical Bold Small R
(char-name '|bfr| (integer->char #x1D42B))
; 𝐬	Mathematical Bold Small S
(char-name '|bfs| (integer->char #x1D42C))
; 𝐭	Mathematical Bold Small T
(char-name '|bft| (integer->char #x1D42D))
; 𝐮	Mathematical Bold Small U
(char-name '|bfu| (integer->char #x1D42E))
; 𝐯	Mathematical Bold Small V
(char-name '|bfv| (integer->char #x1D42F))
; 𝐰	Mathematical Bold Small W
(char-name '|bfw| (integer->char #x1D430))
; 𝐱	Mathematical Bold Small X
(char-name '|bfx| (integer->char #x1D431))
; 𝐲	Mathematical Bold Small Y
(char-name '|bfy| (integer->char #x1D432))
; 𝐳	Mathematical Bold Small Z
(char-name '|bfz| (integer->char #x1D433))
; 𝐴	Mathematical Italic Capital A
(char-name '|itA| (integer->char #x1D434))
; 𝐵	Mathematical Italic Capital B
(char-name '|itB| (integer->char #x1D435))
; 𝐶	Mathematical Italic Capital C
(char-name '|itC| (integer->char #x1D436))
; 𝐷	Mathematical Italic Capital D
(char-name '|itD| (integer->char #x1D437))
; 𝐸	Mathematical Italic Capital E
(char-name '|itE| (integer->char #x1D438))
; 𝐹	Mathematical Italic Capital F
(char-name '|itF| (integer->char #x1D439))
; 𝐺	Mathematical Italic Capital G
(char-name '|itG| (integer->char #x1D43A))
; 𝐻	Mathematical Italic Capital H
(char-name '|itH| (integer->char #x1D43B))
; 𝐼	Mathematical Italic Capital I
(char-name '|itI| (integer->char #x1D43C))
; 𝐽	Mathematical Italic Capital J
(char-name '|itJ| (integer->char #x1D43D))
; 𝐾	Mathematical Italic Capital K
(char-name '|itK| (integer->char #x1D43E))
; 𝐿	Mathematical Italic Capital L
(char-name '|itL| (integer->char #x1D43F))
; 𝑀	Mathematical Italic Capital M
(char-name '|itM| (integer->char #x1D440))
; 𝑁	Mathematical Italic Capital N
(char-name '|itN| (integer->char #x1D441))
; 𝑂	Mathematical Italic Capital O
(char-name '|itO| (integer->char #x1D442))
; 𝑃	Mathematical Italic Capital P
(char-name '|itP| (integer->char #x1D443))
; 𝑄	Mathematical Italic Capital Q
(char-name '|itQ| (integer->char #x1D444))
; 𝑅	Mathematical Italic Capital R
(char-name '|itR| (integer->char #x1D445))
; 𝑆	Mathematical Italic Capital S
(char-name '|itS| (integer->char #x1D446))
; 𝑇	Mathematical Italic Capital T
(char-name '|itT| (integer->char #x1D447))
; 𝑈	Mathematical Italic Capital U
(char-name '|itU| (integer->char #x1D448))
; 𝑉	Mathematical Italic Capital V
(char-name '|itV| (integer->char #x1D449))
; 𝑊	Mathematical Italic Capital W
(char-name '|itW| (integer->char #x1D44A))
; 𝑋	Mathematical Italic Capital X
(char-name '|itX| (integer->char #x1D44B))
; 𝑌	Mathematical Italic Capital Y
(char-name '|itY| (integer->char #x1D44C))
; 𝑍	Mathematical Italic Capital Z
(char-name '|itZ| (integer->char #x1D44D))
; 𝑎	Mathematical Italic Small A
(char-name '|ita| (integer->char #x1D44E))
; 𝑏	Mathematical Italic Small B
(char-name '|itb| (integer->char #x1D44F))
; 𝑐	Mathematical Italic Small C
(char-name '|itc| (integer->char #x1D450))
; 𝑑	Mathematical Italic Small D
(char-name '|itd| (integer->char #x1D451))
; 𝑒	Mathematical Italic Small E
(char-name '|ite| (integer->char #x1D452))
; 𝑓	Mathematical Italic Small F
(char-name '|itf| (integer->char #x1D453))
; 𝑔	Mathematical Italic Small G
(char-name '|itg| (integer->char #x1D454))
; 𝑖	Mathematical Italic Small I
(char-name '|iti| (integer->char #x1D456))
; 𝑗	Mathematical Italic Small J
(char-name '|itj| (integer->char #x1D457))
; 𝑘	Mathematical Italic Small K
(char-name '|itk| (integer->char #x1D458))
; 𝑙	Mathematical Italic Small L
(char-name '|itl| (integer->char #x1D459))
; 𝑚	Mathematical Italic Small M
(char-name '|itm| (integer->char #x1D45A))
; 𝑛	Mathematical Italic Small N
(char-name '|itn| (integer->char #x1D45B))
; 𝑜	Mathematical Italic Small O
(char-name '|ito| (integer->char #x1D45C))
; 𝑝	Mathematical Italic Small P
(char-name '|itp| (integer->char #x1D45D))
; 𝑞	Mathematical Italic Small Q
(char-name '|itq| (integer->char #x1D45E))
; 𝑟	Mathematical Italic Small R
(char-name '|itr| (integer->char #x1D45F))
; 𝑠	Mathematical Italic Small S
(char-name '|its| (integer->char #x1D460))
; 𝑡	Mathematical Italic Small T
(char-name '|itt| (integer->char #x1D461))
; 𝑢	Mathematical Italic Small U
(char-name '|itu| (integer->char #x1D462))
; 𝑣	Mathematical Italic Small V
(char-name '|itv| (integer->char #x1D463))
; 𝑤	Mathematical Italic Small W
(char-name '|itw| (integer->char #x1D464))
; 𝑥	Mathematical Italic Small X
(char-name '|itx| (integer->char #x1D465))
; 𝑦	Mathematical Italic Small Y
(char-name '|ity| (integer->char #x1D466))
; 𝑧	Mathematical Italic Small Z
(char-name '|itz| (integer->char #x1D467))
; 𝑨	Mathematical Bold Italic Capital A
(char-name '|biA| (integer->char #x1D468))
; 𝑩	Mathematical Bold Italic Capital B
(char-name '|biB| (integer->char #x1D469))
; 𝑪	Mathematical Bold Italic Capital C
(char-name '|biC| (integer->char #x1D46A))
; 𝑫	Mathematical Bold Italic Capital D
(char-name '|biD| (integer->char #x1D46B))
; 𝑬	Mathematical Bold Italic Capital E
(char-name '|biE| (integer->char #x1D46C))
; 𝑭	Mathematical Bold Italic Capital F
(char-name '|biF| (integer->char #x1D46D))
; 𝑮	Mathematical Bold Italic Capital G
(char-name '|biG| (integer->char #x1D46E))
; 𝑯	Mathematical Bold Italic Capital H
(char-name '|biH| (integer->char #x1D46F))
; 𝑰	Mathematical Bold Italic Capital I
(char-name '|biI| (integer->char #x1D470))
; 𝑱	Mathematical Bold Italic Capital J
(char-name '|biJ| (integer->char #x1D471))
; 𝑲	Mathematical Bold Italic Capital K
(char-name '|biK| (integer->char #x1D472))
; 𝑳	Mathematical Bold Italic Capital L
(char-name '|biL| (integer->char #x1D473))
; 𝑴	Mathematical Bold Italic Capital M
(char-name '|biM| (integer->char #x1D474))
; 𝑵	Mathematical Bold Italic Capital N
(char-name '|biN| (integer->char #x1D475))
; 𝑶	Mathematical Bold Italic Capital O
(char-name '|biO| (integer->char #x1D476))
; 𝑷	Mathematical Bold Italic Capital P
(char-name '|biP| (integer->char #x1D477))
; 𝑸	Mathematical Bold Italic Capital Q
(char-name '|biQ| (integer->char #x1D478))
; 𝑹	Mathematical Bold Italic Capital R
(char-name '|biR| (integer->char #x1D479))
; 𝑺	Mathematical Bold Italic Capital S
(char-name '|biS| (integer->char #x1D47A))
; 𝑻	Mathematical Bold Italic Capital T
(char-name '|biT| (integer->char #x1D47B))
; 𝑼	Mathematical Bold Italic Capital U
(char-name '|biU| (integer->char #x1D47C))
; 𝑽	Mathematical Bold Italic Capital V
(char-name '|biV| (integer->char #x1D47D))
; 𝑾	Mathematical Bold Italic Capital W
(char-name '|biW| (integer->char #x1D47E))
; 𝑿	Mathematical Bold Italic Capital X
(char-name '|biX| (integer->char #x1D47F))
; 𝒀	Mathematical Bold Italic Capital Y
(char-name '|biY| (integer->char #x1D480))
; 𝒁	Mathematical Bold Italic Capital Z
(char-name '|biZ| (integer->char #x1D481))
; 𝒂	Mathematical Bold Italic Small A
(char-name '|bia| (integer->char #x1D482))
; 𝒃	Mathematical Bold Italic Small B
(char-name '|bib| (integer->char #x1D483))
; 𝒄	Mathematical Bold Italic Small C
(char-name '|bic| (integer->char #x1D484))
; 𝒅	Mathematical Bold Italic Small D
(char-name '|bid| (integer->char #x1D485))
; 𝒆	Mathematical Bold Italic Small E
(char-name '|bie| (integer->char #x1D486))
; 𝒇	Mathematical Bold Italic Small F
(char-name '|bif| (integer->char #x1D487))
; 𝒈	Mathematical Bold Italic Small G
(char-name '|big| (integer->char #x1D488))
; 𝒉	Mathematical Bold Italic Small H
(char-name '|bih| (integer->char #x1D489))
; 𝒊	Mathematical Bold Italic Small I
(char-name '|bii| (integer->char #x1D48A))
; 𝒋	Mathematical Bold Italic Small J
(char-name '|bij| (integer->char #x1D48B))
; 𝒌	Mathematical Bold Italic Small K
(char-name '|bik| (integer->char #x1D48C))
; 𝒍	Mathematical Bold Italic Small L
(char-name '|bil| (integer->char #x1D48D))
; 𝒎	Mathematical Bold Italic Small M
(char-name '|bim| (integer->char #x1D48E))
; 𝒏	Mathematical Bold Italic Small N
(char-name '|bin| (integer->char #x1D48F))
; 𝒐	Mathematical Bold Italic Small O
(char-name '|bio| (integer->char #x1D490))
; 𝒑	Mathematical Bold Italic Small P
(char-name '|bip| (integer->char #x1D491))
; 𝒒	Mathematical Bold Italic Small Q
(char-name '|biq| (integer->char #x1D492))
; 𝒓	Mathematical Bold Italic Small R
(char-name '|bir| (integer->char #x1D493))
; 𝒔	Mathematical Bold Italic Small S
(char-name '|bis| (integer->char #x1D494))
; 𝒕	Mathematical Bold Italic Small T
(char-name '|bit| (integer->char #x1D495))
; 𝒖	Mathematical Bold Italic Small U
(char-name '|biu| (integer->char #x1D496))
; 𝒗	Mathematical Bold Italic Small V
(char-name '|biv| (integer->char #x1D497))
; 𝒘	Mathematical Bold Italic Small W
(char-name '|biw| (integer->char #x1D498))
; 𝒙	Mathematical Bold Italic Small X
(char-name '|bix| (integer->char #x1D499))
; 𝒚	Mathematical Bold Italic Small Y
(char-name '|biy| (integer->char #x1D49A))
; 𝒛	Mathematical Bold Italic Small Z
(char-name '|biz| (integer->char #x1D49B))
; 𝒜	Mathematical Script Capital A
(char-name '|scrA| (integer->char #x1D49C))
; 𝒞	Mathematical Script Capital C
(char-name '|scrC| (integer->char #x1D49E))
; 𝒟	Mathematical Script Capital D
(char-name '|scrD| (integer->char #x1D49F))
; 𝒢	Mathematical Script Capital G
(char-name '|scrG| (integer->char #x1D4A2))
; 𝒥	Mathematical Script Capital J
(char-name '|scrJ| (integer->char #x1D4A5))
; 𝒦	Mathematical Script Capital K
(char-name '|scrK| (integer->char #x1D4A6))
; 𝒩	Mathematical Script Capital N
(char-name '|scrN| (integer->char #x1D4A9))
; 𝒪	Mathematical Script Capital O
(char-name '|scrO| (integer->char #x1D4AA))
; 𝒫	Mathematical Script Capital P
(char-name '|scrP| (integer->char #x1D4AB))
; 𝒬	Mathematical Script Capital Q
(char-name '|scrQ| (integer->char #x1D4AC))
; 𝒮	Mathematical Script Capital S
(char-name '|scrS| (integer->char #x1D4AE))
; 𝒯	Mathematical Script Capital T
(char-name '|scrT| (integer->char #x1D4AF))
; 𝒰	Mathematical Script Capital U
(char-name '|scrU| (integer->char #x1D4B0))
; 𝒱	Mathematical Script Capital V
(char-name '|scrV| (integer->char #x1D4B1))
; 𝒲	Mathematical Script Capital W
(char-name '|scrW| (integer->char #x1D4B2))
; 𝒳	Mathematical Script Capital X
(char-name '|scrX| (integer->char #x1D4B3))
; 𝒴	Mathematical Script Capital Y
(char-name '|scrY| (integer->char #x1D4B4))
; 𝒵	Mathematical Script Capital Z
(char-name '|scrZ| (integer->char #x1D4B5))
; 𝒶	Mathematical Script Small A
(char-name '|scra| (integer->char #x1D4B6))
; 𝒷	Mathematical Script Small B
(char-name '|scrb| (integer->char #x1D4B7))
; 𝒸	Mathematical Script Small C
(char-name '|scrc| (integer->char #x1D4B8))
; 𝒹	Mathematical Script Small D
(char-name '|scrd| (integer->char #x1D4B9))
; 𝒻	Mathematical Script Small F
(char-name '|scrf| (integer->char #x1D4BB))
; 𝒽	Mathematical Script Small H
(char-name '|scrh| (integer->char #x1D4BD))
; 𝒾	Mathematical Script Small I
(char-name '|scri| (integer->char #x1D4BE))
; 𝒿	Mathematical Script Small J
(char-name '|scrj| (integer->char #x1D4BF))
; 𝓀	Mathematical Script Small K
(char-name '|scrk| (integer->char #x1D4C0))
; 𝓁	Mathematical Script Small L
(char-name '|scrl| (integer->char #x1D4C1))
; 𝓂	Mathematical Script Small M
(char-name '|scrm| (integer->char #x1D4C2))
; 𝓃	Mathematical Script Small N
(char-name '|scrn| (integer->char #x1D4C3))
; 𝓅	Mathematical Script Small P
(char-name '|scrp| (integer->char #x1D4C5))
; 𝓆	Mathematical Script Small Q
(char-name '|scrq| (integer->char #x1D4C6))
; 𝓇	Mathematical Script Small R
(char-name '|scrr| (integer->char #x1D4C7))
; 𝓈	Mathematical Script Small S
(char-name '|scrs| (integer->char #x1D4C8))
; 𝓉	Mathematical Script Small T
(char-name '|scrt| (integer->char #x1D4C9))
; 𝓊	Mathematical Script Small U
(char-name '|scru| (integer->char #x1D4CA))
; 𝓋	Mathematical Script Small V
(char-name '|scrv| (integer->char #x1D4CB))
; 𝓌	Mathematical Script Small W
(char-name '|scrw| (integer->char #x1D4CC))
; 𝓍	Mathematical Script Small X
(char-name '|scrx| (integer->char #x1D4CD))
; 𝓎	Mathematical Script Small Y
(char-name '|scry| (integer->char #x1D4CE))
; 𝓏	Mathematical Script Small Z
(char-name '|scrz| (integer->char #x1D4CF))
; 𝓐	Mathematical Bold Script Capital A
(char-name '|bscrA| (integer->char #x1D4D0))
; 𝓑	Mathematical Bold Script Capital B
(char-name '|bscrB| (integer->char #x1D4D1))
; 𝓒	Mathematical Bold Script Capital C
(char-name '|bscrC| (integer->char #x1D4D2))
; 𝓓	Mathematical Bold Script Capital D
(char-name '|bscrD| (integer->char #x1D4D3))
; 𝓔	Mathematical Bold Script Capital E
(char-name '|bscrE| (integer->char #x1D4D4))
; 𝓕	Mathematical Bold Script Capital F
(char-name '|bscrF| (integer->char #x1D4D5))
; 𝓖	Mathematical Bold Script Capital G
(char-name '|bscrG| (integer->char #x1D4D6))
; 𝓗	Mathematical Bold Script Capital H
(char-name '|bscrH| (integer->char #x1D4D7))
; 𝓘	Mathematical Bold Script Capital I
(char-name '|bscrI| (integer->char #x1D4D8))
; 𝓙	Mathematical Bold Script Capital J
(char-name '|bscrJ| (integer->char #x1D4D9))
; 𝓚	Mathematical Bold Script Capital K
(char-name '|bscrK| (integer->char #x1D4DA))
; 𝓛	Mathematical Bold Script Capital L
(char-name '|bscrL| (integer->char #x1D4DB))
; 𝓜	Mathematical Bold Script Capital M
(char-name '|bscrM| (integer->char #x1D4DC))
; 𝓝	Mathematical Bold Script Capital N
(char-name '|bscrN| (integer->char #x1D4DD))
; 𝓞	Mathematical Bold Script Capital O
(char-name '|bscrO| (integer->char #x1D4DE))
; 𝓟	Mathematical Bold Script Capital P
(char-name '|bscrP| (integer->char #x1D4DF))
; 𝓠	Mathematical Bold Script Capital Q
(char-name '|bscrQ| (integer->char #x1D4E0))
; 𝓡	Mathematical Bold Script Capital R
(char-name '|bscrR| (integer->char #x1D4E1))
; 𝓢	Mathematical Bold Script Capital S
(char-name '|bscrS| (integer->char #x1D4E2))
; 𝓣	Mathematical Bold Script Capital T
(char-name '|bscrT| (integer->char #x1D4E3))
; 𝓤	Mathematical Bold Script Capital U
(char-name '|bscrU| (integer->char #x1D4E4))
; 𝓥	Mathematical Bold Script Capital V
(char-name '|bscrV| (integer->char #x1D4E5))
; 𝓦	Mathematical Bold Script Capital W
(char-name '|bscrW| (integer->char #x1D4E6))
; 𝓧	Mathematical Bold Script Capital X
(char-name '|bscrX| (integer->char #x1D4E7))
; 𝓨	Mathematical Bold Script Capital Y
(char-name '|bscrY| (integer->char #x1D4E8))
; 𝓩	Mathematical Bold Script Capital Z
(char-name '|bscrZ| (integer->char #x1D4E9))
; 𝓪	Mathematical Bold Script Small A
(char-name '|bscra| (integer->char #x1D4EA))
; 𝓫	Mathematical Bold Script Small B
(char-name '|bscrb| (integer->char #x1D4EB))
; 𝓬	Mathematical Bold Script Small C
(char-name '|bscrc| (integer->char #x1D4EC))
; 𝓭	Mathematical Bold Script Small D
(char-name '|bscrd| (integer->char #x1D4ED))
; 𝓮	Mathematical Bold Script Small E
(char-name '|bscre| (integer->char #x1D4EE))
; 𝓯	Mathematical Bold Script Small F
(char-name '|bscrf| (integer->char #x1D4EF))
; 𝓰	Mathematical Bold Script Small G
(char-name '|bscrg| (integer->char #x1D4F0))
; 𝓱	Mathematical Bold Script Small H
(char-name '|bscrh| (integer->char #x1D4F1))
; 𝓲	Mathematical Bold Script Small I
(char-name '|bscri| (integer->char #x1D4F2))
; 𝓳	Mathematical Bold Script Small J
(char-name '|bscrj| (integer->char #x1D4F3))
; 𝓴	Mathematical Bold Script Small K
(char-name '|bscrk| (integer->char #x1D4F4))
; 𝓵	Mathematical Bold Script Small L
(char-name '|bscrl| (integer->char #x1D4F5))
; 𝓶	Mathematical Bold Script Small M
(char-name '|bscrm| (integer->char #x1D4F6))
; 𝓷	Mathematical Bold Script Small N
(char-name '|bscrn| (integer->char #x1D4F7))
; 𝓸	Mathematical Bold Script Small O
(char-name '|bscro| (integer->char #x1D4F8))
; 𝓹	Mathematical Bold Script Small P
(char-name '|bscrp| (integer->char #x1D4F9))
; 𝓺	Mathematical Bold Script Small Q
(char-name '|bscrq| (integer->char #x1D4FA))
; 𝓻	Mathematical Bold Script Small R
(char-name '|bscrr| (integer->char #x1D4FB))
; 𝓼	Mathematical Bold Script Small S
(char-name '|bscrs| (integer->char #x1D4FC))
; 𝓽	Mathematical Bold Script Small T
(char-name '|bscrt| (integer->char #x1D4FD))
; 𝓾	Mathematical Bold Script Small U
(char-name '|bscru| (integer->char #x1D4FE))
; 𝓿	Mathematical Bold Script Small V
(char-name '|bscrv| (integer->char #x1D4FF))
; 𝔀	Mathematical Bold Script Small W
(char-name '|bscrw| (integer->char #x1D500))
; 𝔁	Mathematical Bold Script Small X
(char-name '|bscrx| (integer->char #x1D501))
; 𝔂	Mathematical Bold Script Small Y
(char-name '|bscry| (integer->char #x1D502))
; 𝔃	Mathematical Bold Script Small Z
(char-name '|bscrz| (integer->char #x1D503))
; 𝔄	Mathematical Fraktur Capital A
(char-name '|frakA| (integer->char #x1D504))
; 𝔅	Mathematical Fraktur Capital B
(char-name '|frakB| (integer->char #x1D505))
; 𝔇	Mathematical Fraktur Capital D
(char-name '|frakD| (integer->char #x1D507))
; 𝔈	Mathematical Fraktur Capital E
(char-name '|frakE| (integer->char #x1D508))
; 𝔉	Mathematical Fraktur Capital F
(char-name '|frakF| (integer->char #x1D509))
; 𝔊	Mathematical Fraktur Capital G
(char-name '|frakG| (integer->char #x1D50A))
; 𝔍	Mathematical Fraktur Capital J
(char-name '|frakJ| (integer->char #x1D50D))
; 𝔎	Mathematical Fraktur Capital K
(char-name '|frakK| (integer->char #x1D50E))
; 𝔏	Mathematical Fraktur Capital L
(char-name '|frakL| (integer->char #x1D50F))
; 𝔐	Mathematical Fraktur Capital M
(char-name '|frakM| (integer->char #x1D510))
; 𝔑	Mathematical Fraktur Capital N
(char-name '|frakN| (integer->char #x1D511))
; 𝔒	Mathematical Fraktur Capital O
(char-name '|frakO| (integer->char #x1D512))
; 𝔓	Mathematical Fraktur Capital P
(char-name '|frakP| (integer->char #x1D513))
; 𝔔	Mathematical Fraktur Capital Q
(char-name '|frakQ| (integer->char #x1D514))
; 𝔖	Mathematical Fraktur Capital S
(char-name '|frakS| (integer->char #x1D516))
; 𝔗	Mathematical Fraktur Capital T
(char-name '|frakT| (integer->char #x1D517))
; 𝔘	Mathematical Fraktur Capital U
(char-name '|frakU| (integer->char #x1D518))
; 𝔙	Mathematical Fraktur Capital V
(char-name '|frakV| (integer->char #x1D519))
; 𝔚	Mathematical Fraktur Capital W
(char-name '|frakW| (integer->char #x1D51A))
; 𝔛	Mathematical Fraktur Capital X
(char-name '|frakX| (integer->char #x1D51B))
; 𝔜	Mathematical Fraktur Capital Y
(char-name '|frakY| (integer->char #x1D51C))
; 𝔞	Mathematical Fraktur Small A
(char-name '|fraka| (integer->char #x1D51E))
; 𝔟	Mathematical Fraktur Small B
(char-name '|frakb| (integer->char #x1D51F))
; 𝔠	Mathematical Fraktur Small C
(char-name '|frakc| (integer->char #x1D520))
; 𝔡	Mathematical Fraktur Small D
(char-name '|frakd| (integer->char #x1D521))
; 𝔢	Mathematical Fraktur Small E
(char-name '|frake| (integer->char #x1D522))
; 𝔣	Mathematical Fraktur Small F
(char-name '|frakf| (integer->char #x1D523))
; 𝔤	Mathematical Fraktur Small G
(char-name '|frakg| (integer->char #x1D524))
; 𝔥	Mathematical Fraktur Small H
(char-name '|frakh| (integer->char #x1D525))
; 𝔦	Mathematical Fraktur Small I
(char-name '|fraki| (integer->char #x1D526))
; 𝔧	Mathematical Fraktur Small J
(char-name '|frakj| (integer->char #x1D527))
; 𝔨	Mathematical Fraktur Small K
(char-name '|frakk| (integer->char #x1D528))
; 𝔩	Mathematical Fraktur Small L
(char-name '|frakl| (integer->char #x1D529))
; 𝔪	Mathematical Fraktur Small M
(char-name '|frakm| (integer->char #x1D52A))
; 𝔫	Mathematical Fraktur Small N
(char-name '|frakn| (integer->char #x1D52B))
; 𝔬	Mathematical Fraktur Small O
(char-name '|frako| (integer->char #x1D52C))
; 𝔭	Mathematical Fraktur Small P
(char-name '|frakp| (integer->char #x1D52D))
; 𝔮	Mathematical Fraktur Small Q
(char-name '|frakq| (integer->char #x1D52E))
; 𝔯	Mathematical Fraktur Small R
(char-name '|frakr| (integer->char #x1D52F))
; 𝔰	Mathematical Fraktur Small S
(char-name '|fraks| (integer->char #x1D530))
; 𝔱	Mathematical Fraktur Small T
(char-name '|frakt| (integer->char #x1D531))
; 𝔲	Mathematical Fraktur Small U
(char-name '|fraku| (integer->char #x1D532))
; 𝔳	Mathematical Fraktur Small V
(char-name '|frakv| (integer->char #x1D533))
; 𝔴	Mathematical Fraktur Small W
(char-name '|frakw| (integer->char #x1D534))
; 𝔵	Mathematical Fraktur Small X
(char-name '|frakx| (integer->char #x1D535))
; 𝔶	Mathematical Fraktur Small Y
(char-name '|fraky| (integer->char #x1D536))
; 𝔷	Mathematical Fraktur Small Z
(char-name '|frakz| (integer->char #x1D537))
; 𝔸	Mathematical Double-Struck Capital A
(char-name '|bbA| (integer->char #x1D538))
; 𝔹	Mathematical Double-Struck Capital B
(char-name '|bbB| (integer->char #x1D539))
; 𝔻	Mathematical Double-Struck Capital D
(char-name '|bbD| (integer->char #x1D53B))
; 𝔼	Mathematical Double-Struck Capital E
(char-name '|bbE| (integer->char #x1D53C))
; 𝔽	Mathematical Double-Struck Capital F
(char-name '|bbF| (integer->char #x1D53D))
; 𝔾	Mathematical Double-Struck Capital G
(char-name '|bbG| (integer->char #x1D53E))
; 𝕀	Mathematical Double-Struck Capital I
(char-name '|bbI| (integer->char #x1D540))
; 𝕁	Mathematical Double-Struck Capital J
(char-name '|bbJ| (integer->char #x1D541))
; 𝕂	Mathematical Double-Struck Capital K
(char-name '|bbK| (integer->char #x1D542))
; 𝕃	Mathematical Double-Struck Capital L
(char-name '|bbL| (integer->char #x1D543))
; 𝕄	Mathematical Double-Struck Capital M
(char-name '|bbM| (integer->char #x1D544))
; 𝕆	Mathematical Double-Struck Capital O
(char-name '|bbO| (integer->char #x1D546))
; 𝕊	Mathematical Double-Struck Capital S
(char-name '|bbS| (integer->char #x1D54A))
; 𝕋	Mathematical Double-Struck Capital T
(char-name '|bbT| (integer->char #x1D54B))
; 𝕌	Mathematical Double-Struck Capital U
(char-name '|bbU| (integer->char #x1D54C))
; 𝕍	Mathematical Double-Struck Capital V
(char-name '|bbV| (integer->char #x1D54D))
; 𝕎	Mathematical Double-Struck Capital W
(char-name '|bbW| (integer->char #x1D54E))
; 𝕏	Mathematical Double-Struck Capital X
(char-name '|bbX| (integer->char #x1D54F))
; 𝕐	Mathematical Double-Struck Capital Y
(char-name '|bbY| (integer->char #x1D550))
; 𝕒	Mathematical Double-Struck Small A
(char-name '|bba| (integer->char #x1D552))
; 𝕓	Mathematical Double-Struck Small B
(char-name '|bbb| (integer->char #x1D553))
; 𝕔	Mathematical Double-Struck Small C
(char-name '|bbc| (integer->char #x1D554))
; 𝕕	Mathematical Double-Struck Small D
(char-name '|bbd| (integer->char #x1D555))
; 𝕖	Mathematical Double-Struck Small E
(char-name '|bbe| (integer->char #x1D556))
; 𝕗	Mathematical Double-Struck Small F
(char-name '|bbf| (integer->char #x1D557))
; 𝕘	Mathematical Double-Struck Small G
(char-name '|bbg| (integer->char #x1D558))
; 𝕙	Mathematical Double-Struck Small H
(char-name '|bbh| (integer->char #x1D559))
; 𝕚	Mathematical Double-Struck Small I
(char-name '|bbi| (integer->char #x1D55A))
; 𝕛	Mathematical Double-Struck Small J
(char-name '|bbj| (integer->char #x1D55B))
; 𝕜	Mathematical Double-Struck Small K
(char-name '|bbk| (integer->char #x1D55C))
; 𝕝	Mathematical Double-Struck Small L
(char-name '|bbl| (integer->char #x1D55D))
; 𝕞	Mathematical Double-Struck Small M
(char-name '|bbm| (integer->char #x1D55E))
; 𝕟	Mathematical Double-Struck Small N
(char-name '|bbn| (integer->char #x1D55F))
; 𝕠	Mathematical Double-Struck Small O
(char-name '|bbo| (integer->char #x1D560))
; 𝕡	Mathematical Double-Struck Small P
(char-name '|bbp| (integer->char #x1D561))
; 𝕢	Mathematical Double-Struck Small Q
(char-name '|bbq| (integer->char #x1D562))
; 𝕣	Mathematical Double-Struck Small R
(char-name '|bbr| (integer->char #x1D563))
; 𝕤	Mathematical Double-Struck Small S
(char-name '|bbs| (integer->char #x1D564))
; 𝕥	Mathematical Double-Struck Small T
(char-name '|bbt| (integer->char #x1D565))
; 𝕦	Mathematical Double-Struck Small U
(char-name '|bbu| (integer->char #x1D566))
; 𝕧	Mathematical Double-Struck Small V
(char-name '|bbv| (integer->char #x1D567))
; 𝕨	Mathematical Double-Struck Small W
(char-name '|bbw| (integer->char #x1D568))
; 𝕩	Mathematical Double-Struck Small X
(char-name '|bbx| (integer->char #x1D569))
; 𝕪	Mathematical Double-Struck Small Y
(char-name '|bby| (integer->char #x1D56A))
; 𝕫	Mathematical Double-Struck Small Z
(char-name '|bbz| (integer->char #x1D56B))
; 𝕬	Mathematical Bold Fraktur Capital A
(char-name '|bfrakA| (integer->char #x1D56C))
; 𝕭	Mathematical Bold Fraktur Capital B
(char-name '|bfrakB| (integer->char #x1D56D))
; 𝕮	Mathematical Bold Fraktur Capital C
(char-name '|bfrakC| (integer->char #x1D56E))
; 𝕯	Mathematical Bold Fraktur Capital D
(char-name '|bfrakD| (integer->char #x1D56F))
; 𝕰	Mathematical Bold Fraktur Capital E
(char-name '|bfrakE| (integer->char #x1D570))
; 𝕱	Mathematical Bold Fraktur Capital F
(char-name '|bfrakF| (integer->char #x1D571))
; 𝕲	Mathematical Bold Fraktur Capital G
(char-name '|bfrakG| (integer->char #x1D572))
; 𝕳	Mathematical Bold Fraktur Capital H
(char-name '|bfrakH| (integer->char #x1D573))
; 𝕴	Mathematical Bold Fraktur Capital I
(char-name '|bfrakI| (integer->char #x1D574))
; 𝕵	Mathematical Bold Fraktur Capital J
(char-name '|bfrakJ| (integer->char #x1D575))
; 𝕶	Mathematical Bold Fraktur Capital K
(char-name '|bfrakK| (integer->char #x1D576))
; 𝕷	Mathematical Bold Fraktur Capital L
(char-name '|bfrakL| (integer->char #x1D577))
; 𝕸	Mathematical Bold Fraktur Capital M
(char-name '|bfrakM| (integer->char #x1D578))
; 𝕹	Mathematical Bold Fraktur Capital N
(char-name '|bfrakN| (integer->char #x1D579))
; 𝕺	Mathematical Bold Fraktur Capital O
(char-name '|bfrakO| (integer->char #x1D57A))
; 𝕻	Mathematical Bold Fraktur Capital P
(char-name '|bfrakP| (integer->char #x1D57B))
; 𝕼	Mathematical Bold Fraktur Capital Q
(char-name '|bfrakQ| (integer->char #x1D57C))
; 𝕽	Mathematical Bold Fraktur Capital R
(char-name '|bfrakR| (integer->char #x1D57D))
; 𝕾	Mathematical Bold Fraktur Capital S
(char-name '|bfrakS| (integer->char #x1D57E))
; 𝕿	Mathematical Bold Fraktur Capital T
(char-name '|bfrakT| (integer->char #x1D57F))
; 𝖀	Mathematical Bold Fraktur Capital U
(char-name '|bfrakU| (integer->char #x1D580))
; 𝖁	Mathematical Bold Fraktur Capital V
(char-name '|bfrakV| (integer->char #x1D581))
; 𝖂	Mathematical Bold Fraktur Capital W
(char-name '|bfrakW| (integer->char #x1D582))
; 𝖃	Mathematical Bold Fraktur Capital X
(char-name '|bfrakX| (integer->char #x1D583))
; 𝖄	Mathematical Bold Fraktur Capital Y
(char-name '|bfrakY| (integer->char #x1D584))
; 𝖅	Mathematical Bold Fraktur Capital Z
(char-name '|bfrakZ| (integer->char #x1D585))
; 𝖆	Mathematical Bold Fraktur Small A
(char-name '|bfraka| (integer->char #x1D586))
; 𝖇	Mathematical Bold Fraktur Small B
(char-name '|bfrakb| (integer->char #x1D587))
; 𝖈	Mathematical Bold Fraktur Small C
(char-name '|bfrakc| (integer->char #x1D588))
; 𝖉	Mathematical Bold Fraktur Small D
(char-name '|bfrakd| (integer->char #x1D589))
; 𝖊	Mathematical Bold Fraktur Small E
(char-name '|bfrake| (integer->char #x1D58A))
; 𝖋	Mathematical Bold Fraktur Small F
(char-name '|bfrakf| (integer->char #x1D58B))
; 𝖌	Mathematical Bold Fraktur Small G
(char-name '|bfrakg| (integer->char #x1D58C))
; 𝖍	Mathematical Bold Fraktur Small H
(char-name '|bfrakh| (integer->char #x1D58D))
; 𝖎	Mathematical Bold Fraktur Small I
(char-name '|bfraki| (integer->char #x1D58E))
; 𝖏	Mathematical Bold Fraktur Small J
(char-name '|bfrakj| (integer->char #x1D58F))
; 𝖐	Mathematical Bold Fraktur Small K
(char-name '|bfrakk| (integer->char #x1D590))
; 𝖑	Mathematical Bold Fraktur Small L
(char-name '|bfrakl| (integer->char #x1D591))
; 𝖒	Mathematical Bold Fraktur Small M
(char-name '|bfrakm| (integer->char #x1D592))
; 𝖓	Mathematical Bold Fraktur Small N
(char-name '|bfrakn| (integer->char #x1D593))
; 𝖔	Mathematical Bold Fraktur Small O
(char-name '|bfrako| (integer->char #x1D594))
; 𝖕	Mathematical Bold Fraktur Small P
(char-name '|bfrakp| (integer->char #x1D595))
; 𝖖	Mathematical Bold Fraktur Small Q
(char-name '|bfrakq| (integer->char #x1D596))
; 𝖗	Mathematical Bold Fraktur Small R
(char-name '|bfrakr| (integer->char #x1D597))
; 𝖘	Mathematical Bold Fraktur Small S
(char-name '|bfraks| (integer->char #x1D598))
; 𝖙	Mathematical Bold Fraktur Small T
(char-name '|bfrakt| (integer->char #x1D599))
; 𝖚	Mathematical Bold Fraktur Small U
(char-name '|bfraku| (integer->char #x1D59A))
; 𝖛	Mathematical Bold Fraktur Small V
(char-name '|bfrakv| (integer->char #x1D59B))
; 𝖜	Mathematical Bold Fraktur Small W
(char-name '|bfrakw| (integer->char #x1D59C))
; 𝖝	Mathematical Bold Fraktur Small X
(char-name '|bfrakx| (integer->char #x1D59D))
; 𝖞	Mathematical Bold Fraktur Small Y
(char-name '|bfraky| (integer->char #x1D59E))
; 𝖟	Mathematical Bold Fraktur Small Z
(char-name '|bfrakz| (integer->char #x1D59F))
; 𝖠	Mathematical Sans-Serif Capital A
(char-name '|sansA| (integer->char #x1D5A0))
; 𝖡	Mathematical Sans-Serif Capital B
(char-name '|sansB| (integer->char #x1D5A1))
; 𝖢	Mathematical Sans-Serif Capital C
(char-name '|sansC| (integer->char #x1D5A2))
; 𝖣	Mathematical Sans-Serif Capital D
(char-name '|sansD| (integer->char #x1D5A3))
; 𝖤	Mathematical Sans-Serif Capital E
(char-name '|sansE| (integer->char #x1D5A4))
; 𝖥	Mathematical Sans-Serif Capital F
(char-name '|sansF| (integer->char #x1D5A5))
; 𝖦	Mathematical Sans-Serif Capital G
(char-name '|sansG| (integer->char #x1D5A6))
; 𝖧	Mathematical Sans-Serif Capital H
(char-name '|sansH| (integer->char #x1D5A7))
; 𝖨	Mathematical Sans-Serif Capital I
(char-name '|sansI| (integer->char #x1D5A8))
; 𝖩	Mathematical Sans-Serif Capital J
(char-name '|sansJ| (integer->char #x1D5A9))
; 𝖪	Mathematical Sans-Serif Capital K
(char-name '|sansK| (integer->char #x1D5AA))
; 𝖫	Mathematical Sans-Serif Capital L
(char-name '|sansL| (integer->char #x1D5AB))
; 𝖬	Mathematical Sans-Serif Capital M
(char-name '|sansM| (integer->char #x1D5AC))
; 𝖭	Mathematical Sans-Serif Capital N
(char-name '|sansN| (integer->char #x1D5AD))
; 𝖮	Mathematical Sans-Serif Capital O
(char-name '|sansO| (integer->char #x1D5AE))
; 𝖯	Mathematical Sans-Serif Capital P
(char-name '|sansP| (integer->char #x1D5AF))
; 𝖰	Mathematical Sans-Serif Capital Q
(char-name '|sansQ| (integer->char #x1D5B0))
; 𝖱	Mathematical Sans-Serif Capital R
(char-name '|sansR| (integer->char #x1D5B1))
; 𝖲	Mathematical Sans-Serif Capital S
(char-name '|sansS| (integer->char #x1D5B2))
; 𝖳	Mathematical Sans-Serif Capital T
(char-name '|sansT| (integer->char #x1D5B3))
; 𝖴	Mathematical Sans-Serif Capital U
(char-name '|sansU| (integer->char #x1D5B4))
; 𝖵	Mathematical Sans-Serif Capital V
(char-name '|sansV| (integer->char #x1D5B5))
; 𝖶	Mathematical Sans-Serif Capital W
(char-name '|sansW| (integer->char #x1D5B6))
; 𝖷	Mathematical Sans-Serif Capital X
(char-name '|sansX| (integer->char #x1D5B7))
; 𝖸	Mathematical Sans-Serif Capital Y
(char-name '|sansY| (integer->char #x1D5B8))
; 𝖹	Mathematical Sans-Serif Capital Z
(char-name '|sansZ| (integer->char #x1D5B9))
; 𝖺	Mathematical Sans-Serif Small A
(char-name '|sansa| (integer->char #x1D5BA))
; 𝖻	Mathematical Sans-Serif Small B
(char-name '|sansb| (integer->char #x1D5BB))
; 𝖼	Mathematical Sans-Serif Small C
(char-name '|sansc| (integer->char #x1D5BC))
; 𝖽	Mathematical Sans-Serif Small D
(char-name '|sansd| (integer->char #x1D5BD))
; 𝖾	Mathematical Sans-Serif Small E
(char-name '|sanse| (integer->char #x1D5BE))
; 𝖿	Mathematical Sans-Serif Small F
(char-name '|sansf| (integer->char #x1D5BF))
; 𝗀	Mathematical Sans-Serif Small G
(char-name '|sansg| (integer->char #x1D5C0))
; 𝗁	Mathematical Sans-Serif Small H
(char-name '|sansh| (integer->char #x1D5C1))
; 𝗂	Mathematical Sans-Serif Small I
(char-name '|sansi| (integer->char #x1D5C2))
; 𝗃	Mathematical Sans-Serif Small J
(char-name '|sansj| (integer->char #x1D5C3))
; 𝗄	Mathematical Sans-Serif Small K
(char-name '|sansk| (integer->char #x1D5C4))
; 𝗅	Mathematical Sans-Serif Small L
(char-name '|sansl| (integer->char #x1D5C5))
; 𝗆	Mathematical Sans-Serif Small M
(char-name '|sansm| (integer->char #x1D5C6))
; 𝗇	Mathematical Sans-Serif Small N
(char-name '|sansn| (integer->char #x1D5C7))
; 𝗈	Mathematical Sans-Serif Small O
(char-name '|sanso| (integer->char #x1D5C8))
; 𝗉	Mathematical Sans-Serif Small P
(char-name '|sansp| (integer->char #x1D5C9))
; 𝗊	Mathematical Sans-Serif Small Q
(char-name '|sansq| (integer->char #x1D5CA))
; 𝗋	Mathematical Sans-Serif Small R
(char-name '|sansr| (integer->char #x1D5CB))
; 𝗌	Mathematical Sans-Serif Small S
(char-name '|sanss| (integer->char #x1D5CC))
; 𝗍	Mathematical Sans-Serif Small T
(char-name '|sanst| (integer->char #x1D5CD))
; 𝗎	Mathematical Sans-Serif Small U
(char-name '|sansu| (integer->char #x1D5CE))
; 𝗏	Mathematical Sans-Serif Small V
(char-name '|sansv| (integer->char #x1D5CF))
; 𝗐	Mathematical Sans-Serif Small W
(char-name '|sansw| (integer->char #x1D5D0))
; 𝗑	Mathematical Sans-Serif Small X
(char-name '|sansx| (integer->char #x1D5D1))
; 𝗒	Mathematical Sans-Serif Small Y
(char-name '|sansy| (integer->char #x1D5D2))
; 𝗓	Mathematical Sans-Serif Small Z
(char-name '|sansz| (integer->char #x1D5D3))
; 𝗔	Mathematical Sans-Serif Bold Capital A
(char-name '|bsansA| (integer->char #x1D5D4))
; 𝗕	Mathematical Sans-Serif Bold Capital B
(char-name '|bsansB| (integer->char #x1D5D5))
; 𝗖	Mathematical Sans-Serif Bold Capital C
(char-name '|bsansC| (integer->char #x1D5D6))
; 𝗗	Mathematical Sans-Serif Bold Capital D
(char-name '|bsansD| (integer->char #x1D5D7))
; 𝗘	Mathematical Sans-Serif Bold Capital E
(char-name '|bsansE| (integer->char #x1D5D8))
; 𝗙	Mathematical Sans-Serif Bold Capital F
(char-name '|bsansF| (integer->char #x1D5D9))
; 𝗚	Mathematical Sans-Serif Bold Capital G
(char-name '|bsansG| (integer->char #x1D5DA))
; 𝗛	Mathematical Sans-Serif Bold Capital H
(char-name '|bsansH| (integer->char #x1D5DB))
; 𝗜	Mathematical Sans-Serif Bold Capital I
(char-name '|bsansI| (integer->char #x1D5DC))
; 𝗝	Mathematical Sans-Serif Bold Capital J
(char-name '|bsansJ| (integer->char #x1D5DD))
; 𝗞	Mathematical Sans-Serif Bold Capital K
(char-name '|bsansK| (integer->char #x1D5DE))
; 𝗟	Mathematical Sans-Serif Bold Capital L
(char-name '|bsansL| (integer->char #x1D5DF))
; 𝗠	Mathematical Sans-Serif Bold Capital M
(char-name '|bsansM| (integer->char #x1D5E0))
; 𝗡	Mathematical Sans-Serif Bold Capital N
(char-name '|bsansN| (integer->char #x1D5E1))
; 𝗢	Mathematical Sans-Serif Bold Capital O
(char-name '|bsansO| (integer->char #x1D5E2))
; 𝗣	Mathematical Sans-Serif Bold Capital P
(char-name '|bsansP| (integer->char #x1D5E3))
; 𝗤	Mathematical Sans-Serif Bold Capital Q
(char-name '|bsansQ| (integer->char #x1D5E4))
; 𝗥	Mathematical Sans-Serif Bold Capital R
(char-name '|bsansR| (integer->char #x1D5E5))
; 𝗦	Mathematical Sans-Serif Bold Capital S
(char-name '|bsansS| (integer->char #x1D5E6))
; 𝗧	Mathematical Sans-Serif Bold Capital T
(char-name '|bsansT| (integer->char #x1D5E7))
; 𝗨	Mathematical Sans-Serif Bold Capital U
(char-name '|bsansU| (integer->char #x1D5E8))
; 𝗩	Mathematical Sans-Serif Bold Capital V
(char-name '|bsansV| (integer->char #x1D5E9))
; 𝗪	Mathematical Sans-Serif Bold Capital W
(char-name '|bsansW| (integer->char #x1D5EA))
; 𝗫	Mathematical Sans-Serif Bold Capital X
(char-name '|bsansX| (integer->char #x1D5EB))
; 𝗬	Mathematical Sans-Serif Bold Capital Y
(char-name '|bsansY| (integer->char #x1D5EC))
; 𝗭	Mathematical Sans-Serif Bold Capital Z
(char-name '|bsansZ| (integer->char #x1D5ED))
; 𝗮	Mathematical Sans-Serif Bold Small A
(char-name '|bsansa| (integer->char #x1D5EE))
; 𝗯	Mathematical Sans-Serif Bold Small B
(char-name '|bsansb| (integer->char #x1D5EF))
; 𝗰	Mathematical Sans-Serif Bold Small C
(char-name '|bsansc| (integer->char #x1D5F0))
; 𝗱	Mathematical Sans-Serif Bold Small D
(char-name '|bsansd| (integer->char #x1D5F1))
; 𝗲	Mathematical Sans-Serif Bold Small E
(char-name '|bsanse| (integer->char #x1D5F2))
; 𝗳	Mathematical Sans-Serif Bold Small F
(char-name '|bsansf| (integer->char #x1D5F3))
; 𝗴	Mathematical Sans-Serif Bold Small G
(char-name '|bsansg| (integer->char #x1D5F4))
; 𝗵	Mathematical Sans-Serif Bold Small H
(char-name '|bsansh| (integer->char #x1D5F5))
; 𝗶	Mathematical Sans-Serif Bold Small I
(char-name '|bsansi| (integer->char #x1D5F6))
; 𝗷	Mathematical Sans-Serif Bold Small J
(char-name '|bsansj| (integer->char #x1D5F7))
; 𝗸	Mathematical Sans-Serif Bold Small K
(char-name '|bsansk| (integer->char #x1D5F8))
; 𝗹	Mathematical Sans-Serif Bold Small L
(char-name '|bsansl| (integer->char #x1D5F9))
; 𝗺	Mathematical Sans-Serif Bold Small M
(char-name '|bsansm| (integer->char #x1D5FA))
; 𝗻	Mathematical Sans-Serif Bold Small N
(char-name '|bsansn| (integer->char #x1D5FB))
; 𝗼	Mathematical Sans-Serif Bold Small O
(char-name '|bsanso| (integer->char #x1D5FC))
; 𝗽	Mathematical Sans-Serif Bold Small P
(char-name '|bsansp| (integer->char #x1D5FD))
; 𝗾	Mathematical Sans-Serif Bold Small Q
(char-name '|bsansq| (integer->char #x1D5FE))
; 𝗿	Mathematical Sans-Serif Bold Small R
(char-name '|bsansr| (integer->char #x1D5FF))
; 𝘀	Mathematical Sans-Serif Bold Small S
(char-name '|bsanss| (integer->char #x1D600))
; 𝘁	Mathematical Sans-Serif Bold Small T
(char-name '|bsanst| (integer->char #x1D601))
; 𝘂	Mathematical Sans-Serif Bold Small U
(char-name '|bsansu| (integer->char #x1D602))
; 𝘃	Mathematical Sans-Serif Bold Small V
(char-name '|bsansv| (integer->char #x1D603))
; 𝘄	Mathematical Sans-Serif Bold Small W
(char-name '|bsansw| (integer->char #x1D604))
; 𝘅	Mathematical Sans-Serif Bold Small X
(char-name '|bsansx| (integer->char #x1D605))
; 𝘆	Mathematical Sans-Serif Bold Small Y
(char-name '|bsansy| (integer->char #x1D606))
; 𝘇	Mathematical Sans-Serif Bold Small Z
(char-name '|bsansz| (integer->char #x1D607))
; 𝘈	Mathematical Sans-Serif Italic Capital A
(char-name '|isansA| (integer->char #x1D608))
; 𝘉	Mathematical Sans-Serif Italic Capital B
(char-name '|isansB| (integer->char #x1D609))
; 𝘊	Mathematical Sans-Serif Italic Capital C
(char-name '|isansC| (integer->char #x1D60A))
; 𝘋	Mathematical Sans-Serif Italic Capital D
(char-name '|isansD| (integer->char #x1D60B))
; 𝘌	Mathematical Sans-Serif Italic Capital E
(char-name '|isansE| (integer->char #x1D60C))
; 𝘍	Mathematical Sans-Serif Italic Capital F
(char-name '|isansF| (integer->char #x1D60D))
; 𝘎	Mathematical Sans-Serif Italic Capital G
(char-name '|isansG| (integer->char #x1D60E))
; 𝘏	Mathematical Sans-Serif Italic Capital H
(char-name '|isansH| (integer->char #x1D60F))
; 𝘐	Mathematical Sans-Serif Italic Capital I
(char-name '|isansI| (integer->char #x1D610))
; 𝘑	Mathematical Sans-Serif Italic Capital J
(char-name '|isansJ| (integer->char #x1D611))
; 𝘒	Mathematical Sans-Serif Italic Capital K
(char-name '|isansK| (integer->char #x1D612))
; 𝘓	Mathematical Sans-Serif Italic Capital L
(char-name '|isansL| (integer->char #x1D613))
; 𝘔	Mathematical Sans-Serif Italic Capital M
(char-name '|isansM| (integer->char #x1D614))
; 𝘕	Mathematical Sans-Serif Italic Capital N
(char-name '|isansN| (integer->char #x1D615))
; 𝘖	Mathematical Sans-Serif Italic Capital O
(char-name '|isansO| (integer->char #x1D616))
; 𝘗	Mathematical Sans-Serif Italic Capital P
(char-name '|isansP| (integer->char #x1D617))
; 𝘘	Mathematical Sans-Serif Italic Capital Q
(char-name '|isansQ| (integer->char #x1D618))
; 𝘙	Mathematical Sans-Serif Italic Capital R
(char-name '|isansR| (integer->char #x1D619))
; 𝘚	Mathematical Sans-Serif Italic Capital S
(char-name '|isansS| (integer->char #x1D61A))
; 𝘛	Mathematical Sans-Serif Italic Capital T
(char-name '|isansT| (integer->char #x1D61B))
; 𝘜	Mathematical Sans-Serif Italic Capital U
(char-name '|isansU| (integer->char #x1D61C))
; 𝘝	Mathematical Sans-Serif Italic Capital V
(char-name '|isansV| (integer->char #x1D61D))
; 𝘞	Mathematical Sans-Serif Italic Capital W
(char-name '|isansW| (integer->char #x1D61E))
; 𝘟	Mathematical Sans-Serif Italic Capital X
(char-name '|isansX| (integer->char #x1D61F))
; 𝘠	Mathematical Sans-Serif Italic Capital Y
(char-name '|isansY| (integer->char #x1D620))
; 𝘡	Mathematical Sans-Serif Italic Capital Z
(char-name '|isansZ| (integer->char #x1D621))
; 𝘢	Mathematical Sans-Serif Italic Small A
(char-name '|isansa| (integer->char #x1D622))
; 𝘣	Mathematical Sans-Serif Italic Small B
(char-name '|isansb| (integer->char #x1D623))
; 𝘤	Mathematical Sans-Serif Italic Small C
(char-name '|isansc| (integer->char #x1D624))
; 𝘥	Mathematical Sans-Serif Italic Small D
(char-name '|isansd| (integer->char #x1D625))
; 𝘦	Mathematical Sans-Serif Italic Small E
(char-name '|isanse| (integer->char #x1D626))
; 𝘧	Mathematical Sans-Serif Italic Small F
(char-name '|isansf| (integer->char #x1D627))
; 𝘨	Mathematical Sans-Serif Italic Small G
(char-name '|isansg| (integer->char #x1D628))
; 𝘩	Mathematical Sans-Serif Italic Small H
(char-name '|isansh| (integer->char #x1D629))
; 𝘪	Mathematical Sans-Serif Italic Small I
(char-name '|isansi| (integer->char #x1D62A))
; 𝘫	Mathematical Sans-Serif Italic Small J
(char-name '|isansj| (integer->char #x1D62B))
; 𝘬	Mathematical Sans-Serif Italic Small K
(char-name '|isansk| (integer->char #x1D62C))
; 𝘭	Mathematical Sans-Serif Italic Small L
(char-name '|isansl| (integer->char #x1D62D))
; 𝘮	Mathematical Sans-Serif Italic Small M
(char-name '|isansm| (integer->char #x1D62E))
; 𝘯	Mathematical Sans-Serif Italic Small N
(char-name '|isansn| (integer->char #x1D62F))
; 𝘰	Mathematical Sans-Serif Italic Small O
(char-name '|isanso| (integer->char #x1D630))
; 𝘱	Mathematical Sans-Serif Italic Small P
(char-name '|isansp| (integer->char #x1D631))
; 𝘲	Mathematical Sans-Serif Italic Small Q
(char-name '|isansq| (integer->char #x1D632))
; 𝘳	Mathematical Sans-Serif Italic Small R
(char-name '|isansr| (integer->char #x1D633))
; 𝘴	Mathematical Sans-Serif Italic Small S
(char-name '|isanss| (integer->char #x1D634))
; 𝘵	Mathematical Sans-Serif Italic Small T
(char-name '|isanst| (integer->char #x1D635))
; 𝘶	Mathematical Sans-Serif Italic Small U
(char-name '|isansu| (integer->char #x1D636))
; 𝘷	Mathematical Sans-Serif Italic Small V
(char-name '|isansv| (integer->char #x1D637))
; 𝘸	Mathematical Sans-Serif Italic Small W
(char-name '|isansw| (integer->char #x1D638))
; 𝘹	Mathematical Sans-Serif Italic Small X
(char-name '|isansx| (integer->char #x1D639))
; 𝘺	Mathematical Sans-Serif Italic Small Y
(char-name '|isansy| (integer->char #x1D63A))
; 𝘻	Mathematical Sans-Serif Italic Small Z
(char-name '|isansz| (integer->char #x1D63B))
; 𝘼	Mathematical Sans-Serif Bold Italic Capital A
(char-name '|bisansA| (integer->char #x1D63C))
; 𝘽	Mathematical Sans-Serif Bold Italic Capital B
(char-name '|bisansB| (integer->char #x1D63D))
; 𝘾	Mathematical Sans-Serif Bold Italic Capital C
(char-name '|bisansC| (integer->char #x1D63E))
; 𝘿	Mathematical Sans-Serif Bold Italic Capital D
(char-name '|bisansD| (integer->char #x1D63F))
; 𝙀	Mathematical Sans-Serif Bold Italic Capital E
(char-name '|bisansE| (integer->char #x1D640))
; 𝙁	Mathematical Sans-Serif Bold Italic Capital F
(char-name '|bisansF| (integer->char #x1D641))
; 𝙂	Mathematical Sans-Serif Bold Italic Capital G
(char-name '|bisansG| (integer->char #x1D642))
; 𝙃	Mathematical Sans-Serif Bold Italic Capital H
(char-name '|bisansH| (integer->char #x1D643))
; 𝙄	Mathematical Sans-Serif Bold Italic Capital I
(char-name '|bisansI| (integer->char #x1D644))
; 𝙅	Mathematical Sans-Serif Bold Italic Capital J
(char-name '|bisansJ| (integer->char #x1D645))
; 𝙆	Mathematical Sans-Serif Bold Italic Capital K
(char-name '|bisansK| (integer->char #x1D646))
; 𝙇	Mathematical Sans-Serif Bold Italic Capital L
(char-name '|bisansL| (integer->char #x1D647))
; 𝙈	Mathematical Sans-Serif Bold Italic Capital M
(char-name '|bisansM| (integer->char #x1D648))
; 𝙉	Mathematical Sans-Serif Bold Italic Capital N
(char-name '|bisansN| (integer->char #x1D649))
; 𝙊	Mathematical Sans-Serif Bold Italic Capital O
(char-name '|bisansO| (integer->char #x1D64A))
; 𝙋	Mathematical Sans-Serif Bold Italic Capital P
(char-name '|bisansP| (integer->char #x1D64B))
; 𝙌	Mathematical Sans-Serif Bold Italic Capital Q
(char-name '|bisansQ| (integer->char #x1D64C))
; 𝙍	Mathematical Sans-Serif Bold Italic Capital R
(char-name '|bisansR| (integer->char #x1D64D))
; 𝙎	Mathematical Sans-Serif Bold Italic Capital S
(char-name '|bisansS| (integer->char #x1D64E))
; 𝙏	Mathematical Sans-Serif Bold Italic Capital T
(char-name '|bisansT| (integer->char #x1D64F))
; 𝙐	Mathematical Sans-Serif Bold Italic Capital U
(char-name '|bisansU| (integer->char #x1D650))
; 𝙑	Mathematical Sans-Serif Bold Italic Capital V
(char-name '|bisansV| (integer->char #x1D651))
; 𝙒	Mathematical Sans-Serif Bold Italic Capital W
(char-name '|bisansW| (integer->char #x1D652))
; 𝙓	Mathematical Sans-Serif Bold Italic Capital X
(char-name '|bisansX| (integer->char #x1D653))
; 𝙔	Mathematical Sans-Serif Bold Italic Capital Y
(char-name '|bisansY| (integer->char #x1D654))
; 𝙕	Mathematical Sans-Serif Bold Italic Capital Z
(char-name '|bisansZ| (integer->char #x1D655))
; 𝙖	Mathematical Sans-Serif Bold Italic Small A
(char-name '|bisansa| (integer->char #x1D656))
; 𝙗	Mathematical Sans-Serif Bold Italic Small B
(char-name '|bisansb| (integer->char #x1D657))
; 𝙘	Mathematical Sans-Serif Bold Italic Small C
(char-name '|bisansc| (integer->char #x1D658))
; 𝙙	Mathematical Sans-Serif Bold Italic Small D
(char-name '|bisansd| (integer->char #x1D659))
; 𝙚	Mathematical Sans-Serif Bold Italic Small E
(char-name '|bisanse| (integer->char #x1D65A))
; 𝙛	Mathematical Sans-Serif Bold Italic Small F
(char-name '|bisansf| (integer->char #x1D65B))
; 𝙜	Mathematical Sans-Serif Bold Italic Small G
(char-name '|bisansg| (integer->char #x1D65C))
; 𝙝	Mathematical Sans-Serif Bold Italic Small H
(char-name '|bisansh| (integer->char #x1D65D))
; 𝙞	Mathematical Sans-Serif Bold Italic Small I
(char-name '|bisansi| (integer->char #x1D65E))
; 𝙟	Mathematical Sans-Serif Bold Italic Small J
(char-name '|bisansj| (integer->char #x1D65F))
; 𝙠	Mathematical Sans-Serif Bold Italic Small K
(char-name '|bisansk| (integer->char #x1D660))
; 𝙡	Mathematical Sans-Serif Bold Italic Small L
(char-name '|bisansl| (integer->char #x1D661))
; 𝙢	Mathematical Sans-Serif Bold Italic Small M
(char-name '|bisansm| (integer->char #x1D662))
; 𝙣	Mathematical Sans-Serif Bold Italic Small N
(char-name '|bisansn| (integer->char #x1D663))
; 𝙤	Mathematical Sans-Serif Bold Italic Small O
(char-name '|bisanso| (integer->char #x1D664))
; 𝙥	Mathematical Sans-Serif Bold Italic Small P
(char-name '|bisansp| (integer->char #x1D665))
; 𝙦	Mathematical Sans-Serif Bold Italic Small Q
(char-name '|bisansq| (integer->char #x1D666))
; 𝙧	Mathematical Sans-Serif Bold Italic Small R
(char-name '|bisansr| (integer->char #x1D667))
; 𝙨	Mathematical Sans-Serif Bold Italic Small S
(char-name '|bisanss| (integer->char #x1D668))
; 𝙩	Mathematical Sans-Serif Bold Italic Small T
(char-name '|bisanst| (integer->char #x1D669))
; 𝙪	Mathematical Sans-Serif Bold Italic Small U
(char-name '|bisansu| (integer->char #x1D66A))
; 𝙫	Mathematical Sans-Serif Bold Italic Small V
(char-name '|bisansv| (integer->char #x1D66B))
; 𝙬	Mathematical Sans-Serif Bold Italic Small W
(char-name '|bisansw| (integer->char #x1D66C))
; 𝙭	Mathematical Sans-Serif Bold Italic Small X
(char-name '|bisansx| (integer->char #x1D66D))
; 𝙮	Mathematical Sans-Serif Bold Italic Small Y
(char-name '|bisansy| (integer->char #x1D66E))
; 𝙯	Mathematical Sans-Serif Bold Italic Small Z
(char-name '|bisansz| (integer->char #x1D66F))
; 𝙰	Mathematical Monospace Capital A
(char-name '|ttA| (integer->char #x1D670))
; 𝙱	Mathematical Monospace Capital B
(char-name '|ttB| (integer->char #x1D671))
; 𝙲	Mathematical Monospace Capital C
(char-name '|ttC| (integer->char #x1D672))
; 𝙳	Mathematical Monospace Capital D
(char-name '|ttD| (integer->char #x1D673))
; 𝙴	Mathematical Monospace Capital E
(char-name '|ttE| (integer->char #x1D674))
; 𝙵	Mathematical Monospace Capital F
(char-name '|ttF| (integer->char #x1D675))
; 𝙶	Mathematical Monospace Capital G
(char-name '|ttG| (integer->char #x1D676))
; 𝙷	Mathematical Monospace Capital H
(char-name '|ttH| (integer->char #x1D677))
; 𝙸	Mathematical Monospace Capital I
(char-name '|ttI| (integer->char #x1D678))
; 𝙹	Mathematical Monospace Capital J
(char-name '|ttJ| (integer->char #x1D679))
; 𝙺	Mathematical Monospace Capital K
(char-name '|ttK| (integer->char #x1D67A))
; 𝙻	Mathematical Monospace Capital L
(char-name '|ttL| (integer->char #x1D67B))
; 𝙼	Mathematical Monospace Capital M
(char-name '|ttM| (integer->char #x1D67C))
; 𝙽	Mathematical Monospace Capital N
(char-name '|ttN| (integer->char #x1D67D))
; 𝙾	Mathematical Monospace Capital O
(char-name '|ttO| (integer->char #x1D67E))
; 𝙿	Mathematical Monospace Capital P
(char-name '|ttP| (integer->char #x1D67F))
; 𝚀	Mathematical Monospace Capital Q
(char-name '|ttQ| (integer->char #x1D680))
; 𝚁	Mathematical Monospace Capital R
(char-name '|ttR| (integer->char #x1D681))
; 𝚂	Mathematical Monospace Capital S
(char-name '|ttS| (integer->char #x1D682))
; 𝚃	Mathematical Monospace Capital T
(char-name '|ttT| (integer->char #x1D683))
; 𝚄	Mathematical Monospace Capital U
(char-name '|ttU| (integer->char #x1D684))
; 𝚅	Mathematical Monospace Capital V
(char-name '|ttV| (integer->char #x1D685))
; 𝚆	Mathematical Monospace Capital W
(char-name '|ttW| (integer->char #x1D686))
; 𝚇	Mathematical Monospace Capital X
(char-name '|ttX| (integer->char #x1D687))
; 𝚈	Mathematical Monospace Capital Y
(char-name '|ttY| (integer->char #x1D688))
; 𝚉	Mathematical Monospace Capital Z
(char-name '|ttZ| (integer->char #x1D689))
; 𝚊	Mathematical Monospace Small A
(char-name '|tta| (integer->char #x1D68A))
; 𝚋	Mathematical Monospace Small B
(char-name '|ttb| (integer->char #x1D68B))
; 𝚌	Mathematical Monospace Small C
(char-name '|ttc| (integer->char #x1D68C))
; 𝚍	Mathematical Monospace Small D
(char-name '|ttd| (integer->char #x1D68D))
; 𝚎	Mathematical Monospace Small E
(char-name '|tte| (integer->char #x1D68E))
; 𝚏	Mathematical Monospace Small F
(char-name '|ttf| (integer->char #x1D68F))
; 𝚐	Mathematical Monospace Small G
(char-name '|ttg| (integer->char #x1D690))
; 𝚑	Mathematical Monospace Small H
(char-name '|tth| (integer->char #x1D691))
; 𝚒	Mathematical Monospace Small I
(char-name '|tti| (integer->char #x1D692))
; 𝚓	Mathematical Monospace Small J
(char-name '|ttj| (integer->char #x1D693))
; 𝚔	Mathematical Monospace Small K
(char-name '|ttk| (integer->char #x1D694))
; 𝚕	Mathematical Monospace Small L
(char-name '|ttl| (integer->char #x1D695))
; 𝚖	Mathematical Monospace Small M
(char-name '|ttm| (integer->char #x1D696))
; 𝚗	Mathematical Monospace Small N
(char-name '|ttn| (integer->char #x1D697))
; 𝚘	Mathematical Monospace Small O
(char-name '|tto| (integer->char #x1D698))
; 𝚙	Mathematical Monospace Small P
(char-name '|ttp| (integer->char #x1D699))
; 𝚚	Mathematical Monospace Small Q
(char-name '|ttq| (integer->char #x1D69A))
; 𝚛	Mathematical Monospace Small R
(char-name '|ttr| (integer->char #x1D69B))
; 𝚜	Mathematical Monospace Small S
(char-name '|tts| (integer->char #x1D69C))
; 𝚝	Mathematical Monospace Small T
(char-name '|ttt| (integer->char #x1D69D))
; 𝚞	Mathematical Monospace Small U
(char-name '|ttu| (integer->char #x1D69E))
; 𝚟	Mathematical Monospace Small V
(char-name '|ttv| (integer->char #x1D69F))
; 𝚠	Mathematical Monospace Small W
(char-name '|ttw| (integer->char #x1D6A0))
; 𝚡	Mathematical Monospace Small X
(char-name '|ttx| (integer->char #x1D6A1))
; 𝚢	Mathematical Monospace Small Y
(char-name '|tty| (integer->char #x1D6A2))
; 𝚣	Mathematical Monospace Small Z
(char-name '|ttz| (integer->char #x1D6A3))
; 𝚤	Mathematical Italic Small Dotless I
(char-name '|itimath| (integer->char #x1D6A4))
; 𝚥	Mathematical Italic Small Dotless J
(char-name '|itjmath| (integer->char #x1D6A5))
; 𝚨	Mathematical Bold Capital Alpha
(char-name '|bfAlpha| (integer->char #x1D6A8))
; 𝚩	Mathematical Bold Capital Beta
(char-name '|bfBeta| (integer->char #x1D6A9))
; 𝚪	Mathematical Bold Capital Gamma
(char-name '|bfGamma| (integer->char #x1D6AA))
; 𝚫	Mathematical Bold Capital Delta
(char-name '|bfDelta| (integer->char #x1D6AB))
; 𝚬	Mathematical Bold Capital Epsilon
(char-name '|bfEpsilon| (integer->char #x1D6AC))
; 𝚭	Mathematical Bold Capital Zeta
(char-name '|bfZeta| (integer->char #x1D6AD))
; 𝚮	Mathematical Bold Capital Eta
(char-name '|bfEta| (integer->char #x1D6AE))
; 𝚯	Mathematical Bold Capital Theta
(char-name '|bfTheta| (integer->char #x1D6AF))
; 𝚰	Mathematical Bold Capital Iota
(char-name '|bfIota| (integer->char #x1D6B0))
; 𝚱	Mathematical Bold Capital Kappa
(char-name '|bfKappa| (integer->char #x1D6B1))
; 𝚲	Mathematical Bold Capital Lamda
(char-name '|bfLambda| (integer->char #x1D6B2))
; 𝚳	Mathematical Bold Capital Mu
(char-name '|bfMu| (integer->char #x1D6B3))
; 𝚴	Mathematical Bold Capital Nu
(char-name '|bfNu| (integer->char #x1D6B4))
; 𝚵	Mathematical Bold Capital Xi
(char-name '|bfXi| (integer->char #x1D6B5))
; 𝚶	Mathematical Bold Capital Omicron
(char-name '|bfOmicron| (integer->char #x1D6B6))
; 𝚷	Mathematical Bold Capital Pi
(char-name '|bfPi| (integer->char #x1D6B7))
; 𝚸	Mathematical Bold Capital Rho
(char-name '|bfRho| (integer->char #x1D6B8))
; 𝚹	Mathematical Bold Capital Theta Symbol
(char-name '|bfvarTheta| (integer->char #x1D6B9))
; 𝚺	Mathematical Bold Capital Sigma
(char-name '|bfSigma| (integer->char #x1D6BA))
; 𝚻	Mathematical Bold Capital Tau
(char-name '|bfTau| (integer->char #x1D6BB))
; 𝚼	Mathematical Bold Capital Upsilon
(char-name '|bfUpsilon| (integer->char #x1D6BC))
; 𝚽	Mathematical Bold Capital Phi
(char-name '|bfPhi| (integer->char #x1D6BD))
; 𝚾	Mathematical Bold Capital Chi
(char-name '|bfChi| (integer->char #x1D6BE))
; 𝚿	Mathematical Bold Capital Psi
(char-name '|bfPsi| (integer->char #x1D6BF))
; 𝛀	Mathematical Bold Capital Omega
(char-name '|bfOmega| (integer->char #x1D6C0))
; 𝛁	Mathematical Bold Nabla
(char-name '|bfnabla| (integer->char #x1D6C1))
; 𝛂	Mathematical Bold Small Alpha
(char-name '|bfalpha| (integer->char #x1D6C2))
; 𝛃	Mathematical Bold Small Beta
(char-name '|bfbeta| (integer->char #x1D6C3))
; 𝛄	Mathematical Bold Small Gamma
(char-name '|bfgamma| (integer->char #x1D6C4))
; 𝛅	Mathematical Bold Small Delta
(char-name '|bfdelta| (integer->char #x1D6C5))
; 𝛆	Mathematical Bold Small Epsilon
(char-name '|bfepsilon| (integer->char #x1D6C6))
; 𝛇	Mathematical Bold Small Zeta
(char-name '|bfzeta| (integer->char #x1D6C7))
; 𝛈	Mathematical Bold Small Eta
(char-name '|bfeta| (integer->char #x1D6C8))
; 𝛉	Mathematical Bold Small Theta
(char-name '|bftheta| (integer->char #x1D6C9))
; 𝛊	Mathematical Bold Small Iota
(char-name '|bfiota| (integer->char #x1D6CA))
; 𝛋	Mathematical Bold Small Kappa
(char-name '|bfkappa| (integer->char #x1D6CB))
; 𝛌	Mathematical Bold Small Lamda
(char-name '|bflambda| (integer->char #x1D6CC))
; 𝛍	Mathematical Bold Small Mu
(char-name '|bfmu| (integer->char #x1D6CD))
; 𝛎	Mathematical Bold Small Nu
(char-name '|bfnu| (integer->char #x1D6CE))
; 𝛏	Mathematical Bold Small Xi
(char-name '|bfxi| (integer->char #x1D6CF))
; 𝛐	Mathematical Bold Small Omicron
(char-name '|bfomicron| (integer->char #x1D6D0))
; 𝛑	Mathematical Bold Small Pi
(char-name '|bfpi| (integer->char #x1D6D1))
; 𝛒	Mathematical Bold Small Rho
(char-name '|bfrho| (integer->char #x1D6D2))
; 𝛓	Mathematical Bold Small Final Sigma
(char-name '|bfvarsigma| (integer->char #x1D6D3))
; 𝛔	Mathematical Bold Small Sigma
(char-name '|bfsigma| (integer->char #x1D6D4))
; 𝛕	Mathematical Bold Small Tau
(char-name '|bftau| (integer->char #x1D6D5))
; 𝛖	Mathematical Bold Small Upsilon
(char-name '|bfupsilon| (integer->char #x1D6D6))
; 𝛗	Mathematical Bold Small Phi
(char-name '|bfvarphi| (integer->char #x1D6D7))
; 𝛘	Mathematical Bold Small Chi
(char-name '|bfchi| (integer->char #x1D6D8))
; 𝛙	Mathematical Bold Small Psi
(char-name '|bfpsi| (integer->char #x1D6D9))
; 𝛚	Mathematical Bold Small Omega
(char-name '|bfomega| (integer->char #x1D6DA))
; 𝛛	Mathematical Bold Partial Differential
(char-name '|bfpartial| (integer->char #x1D6DB))
; 𝛜	Mathematical Bold Epsilon Symbol
(char-name '|bfvarepsilon| (integer->char #x1D6DC))
; 𝛝	Mathematical Bold Theta Symbol
(char-name '|bfvartheta| (integer->char #x1D6DD))
; 𝛞	Mathematical Bold Kappa Symbol
(char-name '|bfvarkappa| (integer->char #x1D6DE))
; 𝛟	Mathematical Bold Phi Symbol
(char-name '|bfphi| (integer->char #x1D6DF))
; 𝛠	Mathematical Bold Rho Symbol
(char-name '|bfvarrho| (integer->char #x1D6E0))
; 𝛡	Mathematical Bold Pi Symbol
(char-name '|bfvarpi| (integer->char #x1D6E1))
; 𝛢	Mathematical Italic Capital Alpha
(char-name '|itAlpha| (integer->char #x1D6E2))
; 𝛣	Mathematical Italic Capital Beta
(char-name '|itBeta| (integer->char #x1D6E3))
; 𝛤	Mathematical Italic Capital Gamma
(char-name '|itGamma| (integer->char #x1D6E4))
; 𝛥	Mathematical Italic Capital Delta
(char-name '|itDelta| (integer->char #x1D6E5))
; 𝛦	Mathematical Italic Capital Epsilon
(char-name '|itEpsilon| (integer->char #x1D6E6))
; 𝛧	Mathematical Italic Capital Zeta
(char-name '|itZeta| (integer->char #x1D6E7))
; 𝛨	Mathematical Italic Capital Eta
(char-name '|itEta| (integer->char #x1D6E8))
; 𝛩	Mathematical Italic Capital Theta
(char-name '|itTheta| (integer->char #x1D6E9))
; 𝛪	Mathematical Italic Capital Iota
(char-name '|itIota| (integer->char #x1D6EA))
; 𝛫	Mathematical Italic Capital Kappa
(char-name '|itKappa| (integer->char #x1D6EB))
; 𝛬	Mathematical Italic Capital Lamda
(char-name '|itLambda| (integer->char #x1D6EC))
; 𝛭	Mathematical Italic Capital Mu
(char-name '|itMu| (integer->char #x1D6ED))
; 𝛮	Mathematical Italic Capital Nu
(char-name '|itNu| (integer->char #x1D6EE))
; 𝛯	Mathematical Italic Capital Xi
(char-name '|itXi| (integer->char #x1D6EF))
; 𝛰	Mathematical Italic Capital Omicron
(char-name '|itOmicron| (integer->char #x1D6F0))
; 𝛱	Mathematical Italic Capital Pi
(char-name '|itPi| (integer->char #x1D6F1))
; 𝛲	Mathematical Italic Capital Rho
(char-name '|itRho| (integer->char #x1D6F2))
; 𝛳	Mathematical Italic Capital Theta Symbol
(char-name '|itvarTheta| (integer->char #x1D6F3))
; 𝛴	Mathematical Italic Capital Sigma
(char-name '|itSigma| (integer->char #x1D6F4))
; 𝛵	Mathematical Italic Capital Tau
(char-name '|itTau| (integer->char #x1D6F5))
; 𝛶	Mathematical Italic Capital Upsilon
(char-name '|itUpsilon| (integer->char #x1D6F6))
; 𝛷	Mathematical Italic Capital Phi
(char-name '|itPhi| (integer->char #x1D6F7))
; 𝛸	Mathematical Italic Capital Chi
(char-name '|itChi| (integer->char #x1D6F8))
; 𝛹	Mathematical Italic Capital Psi
(char-name '|itPsi| (integer->char #x1D6F9))
; 𝛺	Mathematical Italic Capital Omega
(char-name '|itOmega| (integer->char #x1D6FA))
; 𝛻	Mathematical Italic Nabla
(char-name '|itnabla| (integer->char #x1D6FB))
; 𝛼	Mathematical Italic Small Alpha
(char-name '|italpha| (integer->char #x1D6FC))
; 𝛽	Mathematical Italic Small Beta
(char-name '|itbeta| (integer->char #x1D6FD))
; 𝛾	Mathematical Italic Small Gamma
(char-name '|itgamma| (integer->char #x1D6FE))
; 𝛿	Mathematical Italic Small Delta
(char-name '|itdelta| (integer->char #x1D6FF))
; 𝜀	Mathematical Italic Small Epsilon
(char-name '|itepsilon| (integer->char #x1D700))
; 𝜁	Mathematical Italic Small Zeta
(char-name '|itzeta| (integer->char #x1D701))
; 𝜂	Mathematical Italic Small Eta
(char-name '|iteta| (integer->char #x1D702))
; 𝜃	Mathematical Italic Small Theta
(char-name '|ittheta| (integer->char #x1D703))
; 𝜄	Mathematical Italic Small Iota
(char-name '|itiota| (integer->char #x1D704))
; 𝜅	Mathematical Italic Small Kappa
(char-name '|itkappa| (integer->char #x1D705))
; 𝜆	Mathematical Italic Small Lamda
(char-name '|itlambda| (integer->char #x1D706))
; 𝜇	Mathematical Italic Small Mu
(char-name '|itmu| (integer->char #x1D707))
; 𝜈	Mathematical Italic Small Nu
(char-name '|itnu| (integer->char #x1D708))
; 𝜉	Mathematical Italic Small Xi
(char-name '|itxi| (integer->char #x1D709))
; 𝜊	Mathematical Italic Small Omicron
(char-name '|itomicron| (integer->char #x1D70A))
; 𝜋	Mathematical Italic Small Pi
(char-name '|itpi| (integer->char #x1D70B))
; 𝜌	Mathematical Italic Small Rho
(char-name '|itrho| (integer->char #x1D70C))
; 𝜍	Mathematical Italic Small Final Sigma
(char-name '|itvarsigma| (integer->char #x1D70D))
; 𝜎	Mathematical Italic Small Sigma
(char-name '|itsigma| (integer->char #x1D70E))
; 𝜏	Mathematical Italic Small Tau
(char-name '|ittau| (integer->char #x1D70F))
; 𝜐	Mathematical Italic Small Upsilon
(char-name '|itupsilon| (integer->char #x1D710))
; 𝜑	Mathematical Italic Small Phi
(char-name '|itphi| (integer->char #x1D711))
; 𝜒	Mathematical Italic Small Chi
(char-name '|itchi| (integer->char #x1D712))
; 𝜓	Mathematical Italic Small Psi
(char-name '|itpsi| (integer->char #x1D713))
; 𝜔	Mathematical Italic Small Omega
(char-name '|itomega| (integer->char #x1D714))
; 𝜕	Mathematical Italic Partial Differential
(char-name '|itpartial| (integer->char #x1D715))
; 𝜖	Mathematical Italic Epsilon Symbol
(char-name '|itvarepsilon| (integer->char #x1D716))
; 𝜗	Mathematical Italic Theta Symbol
(char-name '|itvartheta| (integer->char #x1D717))
; 𝜘	Mathematical Italic Kappa Symbol
(char-name '|itvarkappa| (integer->char #x1D718))
; 𝜙	Mathematical Italic Phi Symbol
(char-name '|itvarphi| (integer->char #x1D719))
; 𝜚	Mathematical Italic Rho Symbol
(char-name '|itvarrho| (integer->char #x1D71A))
; 𝜛	Mathematical Italic Pi Symbol
(char-name '|itvarpi| (integer->char #x1D71B))
; 𝜜	Mathematical Bold Italic Capital Alpha
(char-name '|biAlpha| (integer->char #x1D71C))
; 𝜝	Mathematical Bold Italic Capital Beta
(char-name '|biBeta| (integer->char #x1D71D))
; 𝜞	Mathematical Bold Italic Capital Gamma
(char-name '|biGamma| (integer->char #x1D71E))
; 𝜟	Mathematical Bold Italic Capital Delta
(char-name '|biDelta| (integer->char #x1D71F))
; 𝜠	Mathematical Bold Italic Capital Epsilon
(char-name '|biEpsilon| (integer->char #x1D720))
; 𝜡	Mathematical Bold Italic Capital Zeta
(char-name '|biZeta| (integer->char #x1D721))
; 𝜢	Mathematical Bold Italic Capital Eta
(char-name '|biEta| (integer->char #x1D722))
; 𝜣	Mathematical Bold Italic Capital Theta
(char-name '|biTheta| (integer->char #x1D723))
; 𝜤	Mathematical Bold Italic Capital Iota
(char-name '|biIota| (integer->char #x1D724))
; 𝜥	Mathematical Bold Italic Capital Kappa
(char-name '|biKappa| (integer->char #x1D725))
; 𝜦	Mathematical Bold Italic Capital Lamda
(char-name '|biLambda| (integer->char #x1D726))
; 𝜧	Mathematical Bold Italic Capital Mu
(char-name '|biMu| (integer->char #x1D727))
; 𝜨	Mathematical Bold Italic Capital Nu
(char-name '|biNu| (integer->char #x1D728))
; 𝜩	Mathematical Bold Italic Capital Xi
(char-name '|biXi| (integer->char #x1D729))
; 𝜪	Mathematical Bold Italic Capital Omicron
(char-name '|biOmicron| (integer->char #x1D72A))
; 𝜫	Mathematical Bold Italic Capital Pi
(char-name '|biPi| (integer->char #x1D72B))
; 𝜬	Mathematical Bold Italic Capital Rho
(char-name '|biRho| (integer->char #x1D72C))
; 𝜭	Mathematical Bold Italic Capital Theta Symbol
(char-name '|bivarTheta| (integer->char #x1D72D))
; 𝜮	Mathematical Bold Italic Capital Sigma
(char-name '|biSigma| (integer->char #x1D72E))
; 𝜯	Mathematical Bold Italic Capital Tau
(char-name '|biTau| (integer->char #x1D72F))
; 𝜰	Mathematical Bold Italic Capital Upsilon
(char-name '|biUpsilon| (integer->char #x1D730))
; 𝜱	Mathematical Bold Italic Capital Phi
(char-name '|biPhi| (integer->char #x1D731))
; 𝜲	Mathematical Bold Italic Capital Chi
(char-name '|biChi| (integer->char #x1D732))
; 𝜳	Mathematical Bold Italic Capital Psi
(char-name '|biPsi| (integer->char #x1D733))
; 𝜴	Mathematical Bold Italic Capital Omega
(char-name '|biOmega| (integer->char #x1D734))
; 𝜵	Mathematical Bold Italic Nabla
(char-name '|binabla| (integer->char #x1D735))
; 𝜶	Mathematical Bold Italic Small Alpha
(char-name '|bialpha| (integer->char #x1D736))
; 𝜷	Mathematical Bold Italic Small Beta
(char-name '|bibeta| (integer->char #x1D737))
; 𝜸	Mathematical Bold Italic Small Gamma
(char-name '|bigamma| (integer->char #x1D738))
; 𝜹	Mathematical Bold Italic Small Delta
(char-name '|bidelta| (integer->char #x1D739))
; 𝜺	Mathematical Bold Italic Small Epsilon
(char-name '|biepsilon| (integer->char #x1D73A))
; 𝜻	Mathematical Bold Italic Small Zeta
(char-name '|bizeta| (integer->char #x1D73B))
; 𝜼	Mathematical Bold Italic Small Eta
(char-name '|bieta| (integer->char #x1D73C))
; 𝜽	Mathematical Bold Italic Small Theta
(char-name '|bitheta| (integer->char #x1D73D))
; 𝜾	Mathematical Bold Italic Small Iota
(char-name '|biiota| (integer->char #x1D73E))
; 𝜿	Mathematical Bold Italic Small Kappa
(char-name '|bikappa| (integer->char #x1D73F))
; 𝝀	Mathematical Bold Italic Small Lamda
(char-name '|bilambda| (integer->char #x1D740))
; 𝝁	Mathematical Bold Italic Small Mu
(char-name '|bimu| (integer->char #x1D741))
; 𝝂	Mathematical Bold Italic Small Nu
(char-name '|binu| (integer->char #x1D742))
; 𝝃	Mathematical Bold Italic Small Xi
(char-name '|bixi| (integer->char #x1D743))
; 𝝄	Mathematical Bold Italic Small Omicron
(char-name '|biomicron| (integer->char #x1D744))
; 𝝅	Mathematical Bold Italic Small Pi
(char-name '|bipi| (integer->char #x1D745))
; 𝝆	Mathematical Bold Italic Small Rho
(char-name '|birho| (integer->char #x1D746))
; 𝝇	Mathematical Bold Italic Small Final Sigma
(char-name '|bivarsigma| (integer->char #x1D747))
; 𝝈	Mathematical Bold Italic Small Sigma
(char-name '|bisigma| (integer->char #x1D748))
; 𝝉	Mathematical Bold Italic Small Tau
(char-name '|bitau| (integer->char #x1D749))
; 𝝊	Mathematical Bold Italic Small Upsilon
(char-name '|biupsilon| (integer->char #x1D74A))
; 𝝋	Mathematical Bold Italic Small Phi
(char-name '|biphi| (integer->char #x1D74B))
; 𝝌	Mathematical Bold Italic Small Chi
(char-name '|bichi| (integer->char #x1D74C))
; 𝝍	Mathematical Bold Italic Small Psi
(char-name '|bipsi| (integer->char #x1D74D))
; 𝝎	Mathematical Bold Italic Small Omega
(char-name '|biomega| (integer->char #x1D74E))
; 𝝏	Mathematical Bold Italic Partial Differential
(char-name '|bipartial| (integer->char #x1D74F))
; 𝝐	Mathematical Bold Italic Epsilon Symbol
(char-name '|bivarepsilon| (integer->char #x1D750))
; 𝝑	Mathematical Bold Italic Theta Symbol
(char-name '|bivartheta| (integer->char #x1D751))
; 𝝒	Mathematical Bold Italic Kappa Symbol
(char-name '|bivarkappa| (integer->char #x1D752))
; 𝝓	Mathematical Bold Italic Phi Symbol
(char-name '|bivarphi| (integer->char #x1D753))
; 𝝔	Mathematical Bold Italic Rho Symbol
(char-name '|bivarrho| (integer->char #x1D754))
; 𝝕	Mathematical Bold Italic Pi Symbol
(char-name '|bivarpi| (integer->char #x1D755))
; 𝝖	Mathematical Sans-Serif Bold Capital Alpha
(char-name '|bsansAlpha| (integer->char #x1D756))
; 𝝗	Mathematical Sans-Serif Bold Capital Beta
(char-name '|bsansBeta| (integer->char #x1D757))
; 𝝘	Mathematical Sans-Serif Bold Capital Gamma
(char-name '|bsansGamma| (integer->char #x1D758))
; 𝝙	Mathematical Sans-Serif Bold Capital Delta
(char-name '|bsansDelta| (integer->char #x1D759))
; 𝝚	Mathematical Sans-Serif Bold Capital Epsilon
(char-name '|bsansEpsilon| (integer->char #x1D75A))
; 𝝛	Mathematical Sans-Serif Bold Capital Zeta
(char-name '|bsansZeta| (integer->char #x1D75B))
; 𝝜	Mathematical Sans-Serif Bold Capital Eta
(char-name '|bsansEta| (integer->char #x1D75C))
; 𝝝	Mathematical Sans-Serif Bold Capital Theta
(char-name '|bsansTheta| (integer->char #x1D75D))
; 𝝞	Mathematical Sans-Serif Bold Capital Iota
(char-name '|bsansIota| (integer->char #x1D75E))
; 𝝟	Mathematical Sans-Serif Bold Capital Kappa
(char-name '|bsansKappa| (integer->char #x1D75F))
; 𝝠	Mathematical Sans-Serif Bold Capital Lamda
(char-name '|bsansLambda| (integer->char #x1D760))
; 𝝡	Mathematical Sans-Serif Bold Capital Mu
(char-name '|bsansMu| (integer->char #x1D761))
; 𝝢	Mathematical Sans-Serif Bold Capital Nu
(char-name '|bsansNu| (integer->char #x1D762))
; 𝝣	Mathematical Sans-Serif Bold Capital Xi
(char-name '|bsansXi| (integer->char #x1D763))
; 𝝤	Mathematical Sans-Serif Bold Capital Omicron
(char-name '|bsansOmicron| (integer->char #x1D764))
; 𝝥	Mathematical Sans-Serif Bold Capital Pi
(char-name '|bsansPi| (integer->char #x1D765))
; 𝝦	Mathematical Sans-Serif Bold Capital Rho
(char-name '|bsansRho| (integer->char #x1D766))
; 𝝧	Mathematical Sans-Serif Bold Capital Theta Symbol
(char-name '|bsansvarTheta| (integer->char #x1D767))
; 𝝨	Mathematical Sans-Serif Bold Capital Sigma
(char-name '|bsansSigma| (integer->char #x1D768))
; 𝝩	Mathematical Sans-Serif Bold Capital Tau
(char-name '|bsansTau| (integer->char #x1D769))
; 𝝪	Mathematical Sans-Serif Bold Capital Upsilon
(char-name '|bsansUpsilon| (integer->char #x1D76A))
; 𝝫	Mathematical Sans-Serif Bold Capital Phi
(char-name '|bsansPhi| (integer->char #x1D76B))
; 𝝬	Mathematical Sans-Serif Bold Capital Chi
(char-name '|bsansChi| (integer->char #x1D76C))
; 𝝭	Mathematical Sans-Serif Bold Capital Psi
(char-name '|bsansPsi| (integer->char #x1D76D))
; 𝝮	Mathematical Sans-Serif Bold Capital Omega
(char-name '|bsansOmega| (integer->char #x1D76E))
; 𝝯	Mathematical Sans-Serif Bold Nabla
(char-name '|bsansnabla| (integer->char #x1D76F))
; 𝝰	Mathematical Sans-Serif Bold Small Alpha
(char-name '|bsansalpha| (integer->char #x1D770))
; 𝝱	Mathematical Sans-Serif Bold Small Beta
(char-name '|bsansbeta| (integer->char #x1D771))
; 𝝲	Mathematical Sans-Serif Bold Small Gamma
(char-name '|bsansgamma| (integer->char #x1D772))
; 𝝳	Mathematical Sans-Serif Bold Small Delta
(char-name '|bsansdelta| (integer->char #x1D773))
; 𝝴	Mathematical Sans-Serif Bold Small Epsilon
(char-name '|bsansepsilon| (integer->char #x1D774))
; 𝝵	Mathematical Sans-Serif Bold Small Zeta
(char-name '|bsanszeta| (integer->char #x1D775))
; 𝝶	Mathematical Sans-Serif Bold Small Eta
(char-name '|bsanseta| (integer->char #x1D776))
; 𝝷	Mathematical Sans-Serif Bold Small Theta
(char-name '|bsanstheta| (integer->char #x1D777))
; 𝝸	Mathematical Sans-Serif Bold Small Iota
(char-name '|bsansiota| (integer->char #x1D778))
; 𝝹	Mathematical Sans-Serif Bold Small Kappa
(char-name '|bsanskappa| (integer->char #x1D779))
; 𝝺	Mathematical Sans-Serif Bold Small Lamda
(char-name '|bsanslambda| (integer->char #x1D77A))
; 𝝻	Mathematical Sans-Serif Bold Small Mu
(char-name '|bsansmu| (integer->char #x1D77B))
; 𝝼	Mathematical Sans-Serif Bold Small Nu
(char-name '|bsansnu| (integer->char #x1D77C))
; 𝝽	Mathematical Sans-Serif Bold Small Xi
(char-name '|bsansxi| (integer->char #x1D77D))
; 𝝾	Mathematical Sans-Serif Bold Small Omicron
(char-name '|bsansomicron| (integer->char #x1D77E))
; 𝝿	Mathematical Sans-Serif Bold Small Pi
(char-name '|bsanspi| (integer->char #x1D77F))
; 𝞀	Mathematical Sans-Serif Bold Small Rho
(char-name '|bsansrho| (integer->char #x1D780))
; 𝞁	Mathematical Sans-Serif Bold Small Final Sigma
(char-name '|bsansvarsigma| (integer->char #x1D781))
; 𝞂	Mathematical Sans-Serif Bold Small Sigma
(char-name '|bsanssigma| (integer->char #x1D782))
; 𝞃	Mathematical Sans-Serif Bold Small Tau
(char-name '|bsanstau| (integer->char #x1D783))
; 𝞄	Mathematical Sans-Serif Bold Small Upsilon
(char-name '|bsansupsilon| (integer->char #x1D784))
; 𝞅	Mathematical Sans-Serif Bold Small Phi
(char-name '|bsansphi| (integer->char #x1D785))
; 𝞆	Mathematical Sans-Serif Bold Small Chi
(char-name '|bsanschi| (integer->char #x1D786))
; 𝞇	Mathematical Sans-Serif Bold Small Psi
(char-name '|bsanspsi| (integer->char #x1D787))
; 𝞈	Mathematical Sans-Serif Bold Small Omega
(char-name '|bsansomega| (integer->char #x1D788))
; 𝞉	Mathematical Sans-Serif Bold Partial Differential
(char-name '|bsanspartial| (integer->char #x1D789))
; 𝞊	Mathematical Sans-Serif Bold Epsilon Symbol
(char-name '|bsansvarepsilon| (integer->char #x1D78A))
; 𝞋	Mathematical Sans-Serif Bold Theta Symbol
(char-name '|bsansvartheta| (integer->char #x1D78B))
; 𝞌	Mathematical Sans-Serif Bold Kappa Symbol
(char-name '|bsansvarkappa| (integer->char #x1D78C))
; 𝞍	Mathematical Sans-Serif Bold Phi Symbol
(char-name '|bsansvarphi| (integer->char #x1D78D))
; 𝞎	Mathematical Sans-Serif Bold Rho Symbol
(char-name '|bsansvarrho| (integer->char #x1D78E))
; 𝞏	Mathematical Sans-Serif Bold Pi Symbol
(char-name '|bsansvarpi| (integer->char #x1D78F))
; 𝞐	Mathematical Sans-Serif Bold Italic Capital Alpha
(char-name '|bisansAlpha| (integer->char #x1D790))
; 𝞑	Mathematical Sans-Serif Bold Italic Capital Beta
(char-name '|bisansBeta| (integer->char #x1D791))
; 𝞒	Mathematical Sans-Serif Bold Italic Capital Gamma
(char-name '|bisansGamma| (integer->char #x1D792))
; 𝞓	Mathematical Sans-Serif Bold Italic Capital Delta
(char-name '|bisansDelta| (integer->char #x1D793))
; 𝞔	Mathematical Sans-Serif Bold Italic Capital Epsilon
(char-name '|bisansEpsilon| (integer->char #x1D794))
; 𝞕	Mathematical Sans-Serif Bold Italic Capital Zeta
(char-name '|bisansZeta| (integer->char #x1D795))
; 𝞖	Mathematical Sans-Serif Bold Italic Capital Eta
(char-name '|bisansEta| (integer->char #x1D796))
; 𝞗	Mathematical Sans-Serif Bold Italic Capital Theta
(char-name '|bisansTheta| (integer->char #x1D797))
; 𝞘	Mathematical Sans-Serif Bold Italic Capital Iota
(char-name '|bisansIota| (integer->char #x1D798))
; 𝞙	Mathematical Sans-Serif Bold Italic Capital Kappa
(char-name '|bisansKappa| (integer->char #x1D799))
; 𝞚	Mathematical Sans-Serif Bold Italic Capital Lamda
(char-name '|bisansLambda| (integer->char #x1D79A))
; 𝞛	Mathematical Sans-Serif Bold Italic Capital Mu
(char-name '|bisansMu| (integer->char #x1D79B))
; 𝞜	Mathematical Sans-Serif Bold Italic Capital Nu
(char-name '|bisansNu| (integer->char #x1D79C))
; 𝞝	Mathematical Sans-Serif Bold Italic Capital Xi
(char-name '|bisansXi| (integer->char #x1D79D))
; 𝞞	Mathematical Sans-Serif Bold Italic Capital Omicron
(char-name '|bisansOmicron| (integer->char #x1D79E))
; 𝞟	Mathematical Sans-Serif Bold Italic Capital Pi
(char-name '|bisansPi| (integer->char #x1D79F))
; 𝞠	Mathematical Sans-Serif Bold Italic Capital Rho
(char-name '|bisansRho| (integer->char #x1D7A0))
; 𝞡	Mathematical Sans-Serif Bold Italic Capital Theta Symbol
(char-name '|bisansvarTheta| (integer->char #x1D7A1))
; 𝞢	Mathematical Sans-Serif Bold Italic Capital Sigma
(char-name '|bisansSigma| (integer->char #x1D7A2))
; 𝞣	Mathematical Sans-Serif Bold Italic Capital Tau
(char-name '|bisansTau| (integer->char #x1D7A3))
; 𝞤	Mathematical Sans-Serif Bold Italic Capital Upsilon
(char-name '|bisansUpsilon| (integer->char #x1D7A4))
; 𝞥	Mathematical Sans-Serif Bold Italic Capital Phi
(char-name '|bisansPhi| (integer->char #x1D7A5))
; 𝞦	Mathematical Sans-Serif Bold Italic Capital Chi
(char-name '|bisansChi| (integer->char #x1D7A6))
; 𝞧	Mathematical Sans-Serif Bold Italic Capital Psi
(char-name '|bisansPsi| (integer->char #x1D7A7))
; 𝞨	Mathematical Sans-Serif Bold Italic Capital Omega
(char-name '|bisansOmega| (integer->char #x1D7A8))
; 𝞩	Mathematical Sans-Serif Bold Italic Nabla
(char-name '|bisansnabla| (integer->char #x1D7A9))
; 𝞪	Mathematical Sans-Serif Bold Italic Small Alpha
(char-name '|bisansalpha| (integer->char #x1D7AA))
; 𝞫	Mathematical Sans-Serif Bold Italic Small Beta
(char-name '|bisansbeta| (integer->char #x1D7AB))
; 𝞬	Mathematical Sans-Serif Bold Italic Small Gamma
(char-name '|bisansgamma| (integer->char #x1D7AC))
; 𝞭	Mathematical Sans-Serif Bold Italic Small Delta
(char-name '|bisansdelta| (integer->char #x1D7AD))
; 𝞮	Mathematical Sans-Serif Bold Italic Small Epsilon
(char-name '|bisansepsilon| (integer->char #x1D7AE))
; 𝞯	Mathematical Sans-Serif Bold Italic Small Zeta
(char-name '|bisanszeta| (integer->char #x1D7AF))
; 𝞰	Mathematical Sans-Serif Bold Italic Small Eta
(char-name '|bisanseta| (integer->char #x1D7B0))
; 𝞱	Mathematical Sans-Serif Bold Italic Small Theta
(char-name '|bisanstheta| (integer->char #x1D7B1))
; 𝞲	Mathematical Sans-Serif Bold Italic Small Iota
(char-name '|bisansiota| (integer->char #x1D7B2))
; 𝞳	Mathematical Sans-Serif Bold Italic Small Kappa
(char-name '|bisanskappa| (integer->char #x1D7B3))
; 𝞴	Mathematical Sans-Serif Bold Italic Small Lamda
(char-name '|bisanslambda| (integer->char #x1D7B4))
; 𝞵	Mathematical Sans-Serif Bold Italic Small Mu
(char-name '|bisansmu| (integer->char #x1D7B5))
; 𝞶	Mathematical Sans-Serif Bold Italic Small Nu
(char-name '|bisansnu| (integer->char #x1D7B6))
; 𝞷	Mathematical Sans-Serif Bold Italic Small Xi
(char-name '|bisansxi| (integer->char #x1D7B7))
; 𝞸	Mathematical Sans-Serif Bold Italic Small Omicron
(char-name '|bisansomicron| (integer->char #x1D7B8))
; 𝞹	Mathematical Sans-Serif Bold Italic Small Pi
(char-name '|bisanspi| (integer->char #x1D7B9))
; 𝞺	Mathematical Sans-Serif Bold Italic Small Rho
(char-name '|bisansrho| (integer->char #x1D7BA))
; 𝞻	Mathematical Sans-Serif Bold Italic Small Final Sigma
(char-name '|bisansvarsigma| (integer->char #x1D7BB))
; 𝞼	Mathematical Sans-Serif Bold Italic Small Sigma
(char-name '|bisanssigma| (integer->char #x1D7BC))
; 𝞽	Mathematical Sans-Serif Bold Italic Small Tau
(char-name '|bisanstau| (integer->char #x1D7BD))
; 𝞾	Mathematical Sans-Serif Bold Italic Small Upsilon
(char-name '|bisansupsilon| (integer->char #x1D7BE))
; 𝞿	Mathematical Sans-Serif Bold Italic Small Phi
(char-name '|bisansphi| (integer->char #x1D7BF))
; 𝟀	Mathematical Sans-Serif Bold Italic Small Chi
(char-name '|bisanschi| (integer->char #x1D7C0))
; 𝟁	Mathematical Sans-Serif Bold Italic Small Psi
(char-name '|bisanspsi| (integer->char #x1D7C1))
; 𝟂	Mathematical Sans-Serif Bold Italic Small Omega
(char-name '|bisansomega| (integer->char #x1D7C2))
; 𝟃	Mathematical Sans-Serif Bold Italic Partial Differential
(char-name '|bisanspartial| (integer->char #x1D7C3))
; 𝟄	Mathematical Sans-Serif Bold Italic Epsilon Symbol
(char-name '|bisansvarepsilon| (integer->char #x1D7C4))
; 𝟅	Mathematical Sans-Serif Bold Italic Theta Symbol
(char-name '|bisansvartheta| (integer->char #x1D7C5))
; 𝟆	Mathematical Sans-Serif Bold Italic Kappa Symbol
(char-name '|bisansvarkappa| (integer->char #x1D7C6))
; 𝟇	Mathematical Sans-Serif Bold Italic Phi Symbol
(char-name '|bisansvarphi| (integer->char #x1D7C7))
; 𝟈	Mathematical Sans-Serif Bold Italic Rho Symbol
(char-name '|bisansvarrho| (integer->char #x1D7C8))
; 𝟉	Mathematical Sans-Serif Bold Italic Pi Symbol
(char-name '|bisansvarpi| (integer->char #x1D7C9))
; 𝟊	Mathematical Bold Capital Digamma
(char-name '|bfDigamma| (integer->char #x1D7CA))
; 𝟋	Mathematical Bold Small Digamma
(char-name '|bfdigamma| (integer->char #x1D7CB))
; 𝟎	Mathematical Bold Digit Zero
(char-name '|bfzero| (integer->char #x1D7CE))
; 𝟏	Mathematical Bold Digit One
(char-name '|bfone| (integer->char #x1D7CF))
; 𝟐	Mathematical Bold Digit Two
(char-name '|bftwo| (integer->char #x1D7D0))
; 𝟑	Mathematical Bold Digit Three
(char-name '|bfthree| (integer->char #x1D7D1))
; 𝟒	Mathematical Bold Digit Four
(char-name '|bffour| (integer->char #x1D7D2))
; 𝟓	Mathematical Bold Digit Five
(char-name '|bffive| (integer->char #x1D7D3))
; 𝟔	Mathematical Bold Digit Six
(char-name '|bfsix| (integer->char #x1D7D4))
; 𝟕	Mathematical Bold Digit Seven
(char-name '|bfseven| (integer->char #x1D7D5))
; 𝟖	Mathematical Bold Digit Eight
(char-name '|bfeight| (integer->char #x1D7D6))
; 𝟗	Mathematical Bold Digit Nine
(char-name '|bfnine| (integer->char #x1D7D7))
; 𝟘	Mathematical Double-Struck Digit Zero
(char-name '|bbzero| (integer->char #x1D7D8))
; 𝟙	Mathematical Double-Struck Digit One
(char-name '|bbone| (integer->char #x1D7D9))
; 𝟚	Mathematical Double-Struck Digit Two
(char-name '|bbtwo| (integer->char #x1D7DA))
; 𝟛	Mathematical Double-Struck Digit Three
(char-name '|bbthree| (integer->char #x1D7DB))
; 𝟜	Mathematical Double-Struck Digit Four
(char-name '|bbfour| (integer->char #x1D7DC))
; 𝟝	Mathematical Double-Struck Digit Five
(char-name '|bbfive| (integer->char #x1D7DD))
; 𝟞	Mathematical Double-Struck Digit Six
(char-name '|bbsix| (integer->char #x1D7DE))
; 𝟟	Mathematical Double-Struck Digit Seven
(char-name '|bbseven| (integer->char #x1D7DF))
; 𝟠	Mathematical Double-Struck Digit Eight
(char-name '|bbeight| (integer->char #x1D7E0))
; 𝟡	Mathematical Double-Struck Digit Nine
(char-name '|bbnine| (integer->char #x1D7E1))
; 𝟢	Mathematical Sans-Serif Digit Zero
(char-name '|sanszero| (integer->char #x1D7E2))
; 𝟣	Mathematical Sans-Serif Digit One
(char-name '|sansone| (integer->char #x1D7E3))
; 𝟤	Mathematical Sans-Serif Digit Two
(char-name '|sanstwo| (integer->char #x1D7E4))
; 𝟥	Mathematical Sans-Serif Digit Three
(char-name '|sansthree| (integer->char #x1D7E5))
; 𝟦	Mathematical Sans-Serif Digit Four
(char-name '|sansfour| (integer->char #x1D7E6))
; 𝟧	Mathematical Sans-Serif Digit Five
(char-name '|sansfive| (integer->char #x1D7E7))
; 𝟨	Mathematical Sans-Serif Digit Six
(char-name '|sanssix| (integer->char #x1D7E8))
; 𝟩	Mathematical Sans-Serif Digit Seven
(char-name '|sansseven| (integer->char #x1D7E9))
; 𝟪	Mathematical Sans-Serif Digit Eight
(char-name '|sanseight| (integer->char #x1D7EA))
; 𝟫	Mathematical Sans-Serif Digit Nine
(char-name '|sansnine| (integer->char #x1D7EB))
; 𝟬	Mathematical Sans-Serif Bold Digit Zero
(char-name '|bsanszero| (integer->char #x1D7EC))
; 𝟭	Mathematical Sans-Serif Bold Digit One
(char-name '|bsansone| (integer->char #x1D7ED))
; 𝟮	Mathematical Sans-Serif Bold Digit Two
(char-name '|bsanstwo| (integer->char #x1D7EE))
; 𝟯	Mathematical Sans-Serif Bold Digit Three
(char-name '|bsansthree| (integer->char #x1D7EF))
; 𝟰	Mathematical Sans-Serif Bold Digit Four
(char-name '|bsansfour| (integer->char #x1D7F0))
; 𝟱	Mathematical Sans-Serif Bold Digit Five
(char-name '|bsansfive| (integer->char #x1D7F1))
; 𝟲	Mathematical Sans-Serif Bold Digit Six
(char-name '|bsanssix| (integer->char #x1D7F2))
; 𝟳	Mathematical Sans-Serif Bold Digit Seven
(char-name '|bsansseven| (integer->char #x1D7F3))
; 𝟴	Mathematical Sans-Serif Bold Digit Eight
(char-name '|bsanseight| (integer->char #x1D7F4))
; 𝟵	Mathematical Sans-Serif Bold Digit Nine
(char-name '|bsansnine| (integer->char #x1D7F5))
; 𝟶	Mathematical Monospace Digit Zero
(char-name '|ttzero| (integer->char #x1D7F6))
; 𝟷	Mathematical Monospace Digit One
(char-name '|ttone| (integer->char #x1D7F7))
; 𝟸	Mathematical Monospace Digit Two
(char-name '|tttwo| (integer->char #x1D7F8))
; 𝟹	Mathematical Monospace Digit Three
(char-name '|ttthree| (integer->char #x1D7F9))
; 𝟺	Mathematical Monospace Digit Four
(char-name '|ttfour| (integer->char #x1D7FA))
; 𝟻	Mathematical Monospace Digit Five
(char-name '|ttfive| (integer->char #x1D7FB))
; 𝟼	Mathematical Monospace Digit Six
(char-name '|ttsix| (integer->char #x1D7FC))
; 𝟽	Mathematical Monospace Digit Seven
(char-name '|ttseven| (integer->char #x1D7FD))
; 𝟾	Mathematical Monospace Digit Eight
(char-name '|tteight| (integer->char #x1D7FE))
; 𝟿	Mathematical Monospace Digit Nine
(char-name '|ttnine| (integer->char #x1D7FF))
; 🀄	Mahjong Tile Red Dragon
(char-name '|:mahjong:| (integer->char #x1F004))
; 🃏	Playing Card Black Joker
(char-name '|:black_joker:| (integer->char #x1F0CF))
; 🅰	Negative Squared Latin Capital Letter A
(char-name '|:a:| (integer->char #x1F170))
; 🅱	Negative Squared Latin Capital Letter B
(char-name '|:b:| (integer->char #x1F171))
; 🅾	Negative Squared Latin Capital Letter O
(char-name '|:o2:| (integer->char #x1F17E))
; 🅿	Negative Squared Latin Capital Letter P
(char-name '|:parking:| (integer->char #x1F17F))
; 🆎	Negative Squared Ab
(char-name '|:ab:| (integer->char #x1F18E))
; 🆑	Squared Cl
(char-name '|:cl:| (integer->char #x1F191))
; 🆒	Squared Cool
(char-name '|:cool:| (integer->char #x1F192))
; 🆓	Squared Free
(char-name '|:free:| (integer->char #x1F193))
; 🆔	Squared Id
(char-name '|:id:| (integer->char #x1F194))
; 🆕	Squared New
(char-name '|:new:| (integer->char #x1F195))
; 🆖	Squared Ng
(char-name '|:ng:| (integer->char #x1F196))
; 🆗	Squared Ok
(char-name '|:ok:| (integer->char #x1F197))
; 🆘	Squared Sos
(char-name '|:sos:| (integer->char #x1F198))
; 🆙	Squared Up With Exclamation Mark
(char-name '|:up:| (integer->char #x1F199))
; 🆚	Squared Vs
(char-name '|:vs:| (integer->char #x1F19A))
; 🈁	Squared Katakana Koko
(char-name '|:koko:| (integer->char #x1F201))
; 🈂	Squared Katakana Sa
(char-name '|:sa:| (integer->char #x1F202))
; 🈚	Squared Cjk Unified Ideograph-7121
(char-name '|:u7121:| (integer->char #x1F21A))
; 🈯	Squared Cjk Unified Ideograph-6307
(char-name '|:u6307:| (integer->char #x1F22F))
; 🈲	Squared Cjk Unified Ideograph-7981
(char-name '|:u7981:| (integer->char #x1F232))
; 🈳	Squared Cjk Unified Ideograph-7A7A
(char-name '|:u7a7a:| (integer->char #x1F233))
; 🈴	Squared Cjk Unified Ideograph-5408
(char-name '|:u5408:| (integer->char #x1F234))
; 🈵	Squared Cjk Unified Ideograph-6E80
(char-name '|:u6e80:| (integer->char #x1F235))
; 🈶	Squared Cjk Unified Ideograph-6709
(char-name '|:u6709:| (integer->char #x1F236))
; 🈷	Squared Cjk Unified Ideograph-6708
(char-name '|:u6708:| (integer->char #x1F237))
; 🈸	Squared Cjk Unified Ideograph-7533
(char-name '|:u7533:| (integer->char #x1F238))
; 🈹	Squared Cjk Unified Ideograph-5272
(char-name '|:u5272:| (integer->char #x1F239))
; 🈺	Squared Cjk Unified Ideograph-55B6
(char-name '|:u55b6:| (integer->char #x1F23A))
; 🉐	Circled Ideograph Advantage
(char-name '|:ideograph_advantage:| (integer->char #x1F250))
; 🉑	Circled Ideograph Accept
(char-name '|:accept:| (integer->char #x1F251))
; 🌀	Cyclone
(char-name '|:cyclone:| (integer->char #x1F300))
; 🌁	Foggy
(char-name '|:foggy:| (integer->char #x1F301))
; 🌂	Closed Umbrella
(char-name '|:closed_umbrella:| (integer->char #x1F302))
; 🌃	Night With Stars
(char-name '|:night_with_stars:| (integer->char #x1F303))
; 🌄	Sunrise Over Mountains
(char-name '|:sunrise_over_mountains:| (integer->char #x1F304))
; 🌅	Sunrise
(char-name '|:sunrise:| (integer->char #x1F305))
; 🌆	Cityscape At Dusk
(char-name '|:city_sunset:| (integer->char #x1F306))
; 🌇	Sunset Over Buildings
(char-name '|:city_sunrise:| (integer->char #x1F307))
; 🌈	Rainbow
(char-name '|:rainbow:| (integer->char #x1F308))
; 🌉	Bridge At Night
(char-name '|:bridge_at_night:| (integer->char #x1F309))
; 🌊	Water Wave
(char-name '|:ocean:| (integer->char #x1F30A))
; 🌋	Volcano
(char-name '|:volcano:| (integer->char #x1F30B))
; 🌌	Milky Way
(char-name '|:milky_way:| (integer->char #x1F30C))
; 🌍	Earth Globe Europe-Africa
(char-name '|:earth_africa:| (integer->char #x1F30D))
; 🌎	Earth Globe Americas
(char-name '|:earth_americas:| (integer->char #x1F30E))
; 🌏	Earth Globe Asia-Australia
(char-name '|:earth_asia:| (integer->char #x1F30F))
; 🌐	Globe With Meridians
(char-name '|:globe_with_meridians:| (integer->char #x1F310))
; 🌑	New Moon Symbol
(char-name '|:new_moon:| (integer->char #x1F311))
; 🌒	Waxing Crescent Moon Symbol
(char-name '|:waxing_crescent_moon:| (integer->char #x1F312))
; 🌓	First Quarter Moon Symbol
(char-name '|:first_quarter_moon:| (integer->char #x1F313))
; 🌔	Waxing Gibbous Moon Symbol
(char-name '|:moon:| (integer->char #x1F314))
; 🌕	Full Moon Symbol
(char-name '|:full_moon:| (integer->char #x1F315))
; 🌖	Waning Gibbous Moon Symbol
(char-name '|:waning_gibbous_moon:| (integer->char #x1F316))
; 🌗	Last Quarter Moon Symbol
(char-name '|:last_quarter_moon:| (integer->char #x1F317))
; 🌘	Waning Crescent Moon Symbol
(char-name '|:waning_crescent_moon:| (integer->char #x1F318))
; 🌙	Crescent Moon
(char-name '|:crescent_moon:| (integer->char #x1F319))
; 🌚	New Moon With Face
(char-name '|:new_moon_with_face:| (integer->char #x1F31A))
; 🌛	First Quarter Moon With Face
(char-name '|:first_quarter_moon_with_face:| (integer->char #x1F31B))
; 🌜	Last Quarter Moon With Face
(char-name '|:last_quarter_moon_with_face:| (integer->char #x1F31C))
; 🌝	Full Moon With Face
(char-name '|:full_moon_with_face:| (integer->char #x1F31D))
; 🌞	Sun With Face
(char-name '|:sun_with_face:| (integer->char #x1F31E))
; 🌟	Glowing Star
(char-name '|:star2:| (integer->char #x1F31F))
; 🌠	Shooting Star
(char-name '|:stars:| (integer->char #x1F320))
; 🌰	Chestnut
(char-name '|:chestnut:| (integer->char #x1F330))
; 🌱	Seedling
(char-name '|:seedling:| (integer->char #x1F331))
; 🌲	Evergreen Tree
(char-name '|:evergreen_tree:| (integer->char #x1F332))
; 🌳	Deciduous Tree
(char-name '|:deciduous_tree:| (integer->char #x1F333))
; 🌴	Palm Tree
(char-name '|:palm_tree:| (integer->char #x1F334))
; 🌵	Cactus
(char-name '|:cactus:| (integer->char #x1F335))
; 🌷	Tulip
(char-name '|:tulip:| (integer->char #x1F337))
; 🌸	Cherry Blossom
(char-name '|:cherry_blossom:| (integer->char #x1F338))
; 🌹	Rose
(char-name '|:rose:| (integer->char #x1F339))
; 🌺	Hibiscus
(char-name '|:hibiscus:| (integer->char #x1F33A))
; 🌻	Sunflower
(char-name '|:sunflower:| (integer->char #x1F33B))
; 🌼	Blossom
(char-name '|:blossom:| (integer->char #x1F33C))
; 🌽	Ear Of Maize
(char-name '|:corn:| (integer->char #x1F33D))
; 🌾	Ear Of Rice
(char-name '|:ear_of_rice:| (integer->char #x1F33E))
; 🌿	Herb
(char-name '|:herb:| (integer->char #x1F33F))
; 🍀	Four Leaf Clover
(char-name '|:four_leaf_clover:| (integer->char #x1F340))
; 🍁	Maple Leaf
(char-name '|:maple_leaf:| (integer->char #x1F341))
; 🍂	Fallen Leaf
(char-name '|:fallen_leaf:| (integer->char #x1F342))
; 🍃	Leaf Fluttering In Wind
(char-name '|:leaves:| (integer->char #x1F343))
; 🍄	Mushroom
(char-name '|:mushroom:| (integer->char #x1F344))
; 🍅	Tomato
(char-name '|:tomato:| (integer->char #x1F345))
; 🍆	Aubergine
(char-name '|:eggplant:| (integer->char #x1F346))
; 🍇	Grapes
(char-name '|:grapes:| (integer->char #x1F347))
; 🍈	Melon
(char-name '|:melon:| (integer->char #x1F348))
; 🍉	Watermelon
(char-name '|:watermelon:| (integer->char #x1F349))
; 🍊	Tangerine
(char-name '|:tangerine:| (integer->char #x1F34A))
; 🍋	Lemon
(char-name '|:lemon:| (integer->char #x1F34B))
; 🍌	Banana
(char-name '|:banana:| (integer->char #x1F34C))
; 🍍	Pineapple
(char-name '|:pineapple:| (integer->char #x1F34D))
; 🍎	Red Apple
(char-name '|:apple:| (integer->char #x1F34E))
; 🍏	Green Apple
(char-name '|:green_apple:| (integer->char #x1F34F))
; 🍐	Pear
(char-name '|:pear:| (integer->char #x1F350))
; 🍑	Peach
(char-name '|:peach:| (integer->char #x1F351))
; 🍒	Cherries
(char-name '|:cherries:| (integer->char #x1F352))
; 🍓	Strawberry
(char-name '|:strawberry:| (integer->char #x1F353))
; 🍔	Hamburger
(char-name '|:hamburger:| (integer->char #x1F354))
; 🍕	Slice Of Pizza
(char-name '|:pizza:| (integer->char #x1F355))
; 🍖	Meat On Bone
(char-name '|:meat_on_bone:| (integer->char #x1F356))
; 🍗	Poultry Leg
(char-name '|:poultry_leg:| (integer->char #x1F357))
; 🍘	Rice Cracker
(char-name '|:rice_cracker:| (integer->char #x1F358))
; 🍙	Rice Ball
(char-name '|:rice_ball:| (integer->char #x1F359))
; 🍚	Cooked Rice
(char-name '|:rice:| (integer->char #x1F35A))
; 🍛	Curry And Rice
(char-name '|:curry:| (integer->char #x1F35B))
; 🍜	Steaming Bowl
(char-name '|:ramen:| (integer->char #x1F35C))
; 🍝	Spaghetti
(char-name '|:spaghetti:| (integer->char #x1F35D))
; 🍞	Bread
(char-name '|:bread:| (integer->char #x1F35E))
; 🍟	French Fries
(char-name '|:fries:| (integer->char #x1F35F))
; 🍠	Roasted Sweet Potato
(char-name '|:sweet_potato:| (integer->char #x1F360))
; 🍡	Dango
(char-name '|:dango:| (integer->char #x1F361))
; 🍢	Oden
(char-name '|:oden:| (integer->char #x1F362))
; 🍣	Sushi
(char-name '|:sushi:| (integer->char #x1F363))
; 🍤	Fried Shrimp
(char-name '|:fried_shrimp:| (integer->char #x1F364))
; 🍥	Fish Cake With Swirl Design
(char-name '|:fish_cake:| (integer->char #x1F365))
; 🍦	Soft Ice Cream
(char-name '|:icecream:| (integer->char #x1F366))
; 🍧	Shaved Ice
(char-name '|:shaved_ice:| (integer->char #x1F367))
; 🍨	Ice Cream
(char-name '|:ice_cream:| (integer->char #x1F368))
; 🍩	Doughnut
(char-name '|:doughnut:| (integer->char #x1F369))
; 🍪	Cookie
(char-name '|:cookie:| (integer->char #x1F36A))
; 🍫	Chocolate Bar
(char-name '|:chocolate_bar:| (integer->char #x1F36B))
; 🍬	Candy
(char-name '|:candy:| (integer->char #x1F36C))
; 🍭	Lollipop
(char-name '|:lollipop:| (integer->char #x1F36D))
; 🍮	Custard
(char-name '|:custard:| (integer->char #x1F36E))
; 🍯	Honey Pot
(char-name '|:honey_pot:| (integer->char #x1F36F))
; 🍰	Shortcake
(char-name '|:cake:| (integer->char #x1F370))
; 🍱	Bento Box
(char-name '|:bento:| (integer->char #x1F371))
; 🍲	Pot Of Food
(char-name '|:stew:| (integer->char #x1F372))
; 🍳	Cooking
(char-name '|:egg:| (integer->char #x1F373))
; 🍴	Fork And Knife
(char-name '|:fork_and_knife:| (integer->char #x1F374))
; 🍵	Teacup Without Handle
(char-name '|:tea:| (integer->char #x1F375))
; 🍶	Sake Bottle And Cup
(char-name '|:sake:| (integer->char #x1F376))
; 🍷	Wine Glass
(char-name '|:wine_glass:| (integer->char #x1F377))
; 🍸	Cocktail Glass
(char-name '|:cocktail:| (integer->char #x1F378))
; 🍹	Tropical Drink
(char-name '|:tropical_drink:| (integer->char #x1F379))
; 🍺	Beer Mug
(char-name '|:beer:| (integer->char #x1F37A))
; 🍻	Clinking Beer Mugs
(char-name '|:beers:| (integer->char #x1F37B))
; 🍼	Baby Bottle
(char-name '|:baby_bottle:| (integer->char #x1F37C))
; 🎀	Ribbon
(char-name '|:ribbon:| (integer->char #x1F380))
; 🎁	Wrapped Present
(char-name '|:gift:| (integer->char #x1F381))
; 🎂	Birthday Cake
(char-name '|:birthday:| (integer->char #x1F382))
; 🎃	Jack-O-Lantern
(char-name '|:jack_o_lantern:| (integer->char #x1F383))
; 🎄	Christmas Tree
(char-name '|:christmas_tree:| (integer->char #x1F384))
; 🎅	Father Christmas
(char-name '|:santa:| (integer->char #x1F385))
; 🎆	Fireworks
(char-name '|:fireworks:| (integer->char #x1F386))
; 🎇	Firework Sparkler
(char-name '|:sparkler:| (integer->char #x1F387))
; 🎈	Balloon
(char-name '|:balloon:| (integer->char #x1F388))
; 🎉	Party Popper
(char-name '|:tada:| (integer->char #x1F389))
; 🎊	Confetti Ball
(char-name '|:confetti_ball:| (integer->char #x1F38A))
; 🎋	Tanabata Tree
(char-name '|:tanabata_tree:| (integer->char #x1F38B))
; 🎌	Crossed Flags
(char-name '|:crossed_flags:| (integer->char #x1F38C))
; 🎍	Pine Decoration
(char-name '|:bamboo:| (integer->char #x1F38D))
; 🎎	Japanese Dolls
(char-name '|:dolls:| (integer->char #x1F38E))
; 🎏	Carp Streamer
(char-name '|:flags:| (integer->char #x1F38F))
; 🎐	Wind Chime
(char-name '|:wind_chime:| (integer->char #x1F390))
; 🎑	Moon Viewing Ceremony
(char-name '|:rice_scene:| (integer->char #x1F391))
; 🎒	School Satchel
(char-name '|:school_satchel:| (integer->char #x1F392))
; 🎓	Graduation Cap
(char-name '|:mortar_board:| (integer->char #x1F393))
; 🎠	Carousel Horse
(char-name '|:carousel_horse:| (integer->char #x1F3A0))
; 🎡	Ferris Wheel
(char-name '|:ferris_wheel:| (integer->char #x1F3A1))
; 🎢	Roller Coaster
(char-name '|:roller_coaster:| (integer->char #x1F3A2))
; 🎣	Fishing Pole And Fish
(char-name '|:fishing_pole_and_fish:| (integer->char #x1F3A3))
; 🎤	Microphone
(char-name '|:microphone:| (integer->char #x1F3A4))
; 🎥	Movie Camera
(char-name '|:movie_camera:| (integer->char #x1F3A5))
; 🎦	Cinema
(char-name '|:cinema:| (integer->char #x1F3A6))
; 🎧	Headphone
(char-name '|:headphones:| (integer->char #x1F3A7))
; 🎨	Artist Palette
(char-name '|:art:| (integer->char #x1F3A8))
; 🎩	Top Hat
(char-name '|:tophat:| (integer->char #x1F3A9))
; 🎪	Circus Tent
(char-name '|:circus_tent:| (integer->char #x1F3AA))
; 🎫	Ticket
(char-name '|:ticket:| (integer->char #x1F3AB))
; 🎬	Clapper Board
(char-name '|:clapper:| (integer->char #x1F3AC))
; 🎭	Performing Arts
(char-name '|:performing_arts:| (integer->char #x1F3AD))
; 🎮	Video Game
(char-name '|:video_game:| (integer->char #x1F3AE))
; 🎯	Direct Hit
(char-name '|:dart:| (integer->char #x1F3AF))
; 🎰	Slot Machine
(char-name '|:slot_machine:| (integer->char #x1F3B0))
; 🎱	Billiards
(char-name '|:8ball:| (integer->char #x1F3B1))
; 🎲	Game Die
(char-name '|:game_die:| (integer->char #x1F3B2))
; 🎳	Bowling
(char-name '|:bowling:| (integer->char #x1F3B3))
; 🎴	Flower Playing Cards
(char-name '|:flower_playing_cards:| (integer->char #x1F3B4))
; 🎵	Musical Note
(char-name '|:musical_note:| (integer->char #x1F3B5))
; 🎶	Multiple Musical Notes
(char-name '|:notes:| (integer->char #x1F3B6))
; 🎷	Saxophone
(char-name '|:saxophone:| (integer->char #x1F3B7))
; 🎸	Guitar
(char-name '|:guitar:| (integer->char #x1F3B8))
; 🎹	Musical Keyboard
(char-name '|:musical_keyboard:| (integer->char #x1F3B9))
; 🎺	Trumpet
(char-name '|:trumpet:| (integer->char #x1F3BA))
; 🎻	Violin
(char-name '|:violin:| (integer->char #x1F3BB))
; 🎼	Musical Score
(char-name '|:musical_score:| (integer->char #x1F3BC))
; 🎽	Running Shirt With Sash
(char-name '|:running_shirt_with_sash:| (integer->char #x1F3BD))
; 🎾	Tennis Racquet And Ball
(char-name '|:tennis:| (integer->char #x1F3BE))
; 🎿	Ski And Ski Boot
(char-name '|:ski:| (integer->char #x1F3BF))
; 🏀	Basketball And Hoop
(char-name '|:basketball:| (integer->char #x1F3C0))
; 🏁	Chequered Flag
(char-name '|:checkered_flag:| (integer->char #x1F3C1))
; 🏂	Snowboarder
(char-name '|:snowboarder:| (integer->char #x1F3C2))
; 🏃	Runner
(char-name '|:runner:| (integer->char #x1F3C3))
; 🏄	Surfer
(char-name '|:surfer:| (integer->char #x1F3C4))
; 🏆	Trophy
(char-name '|:trophy:| (integer->char #x1F3C6))
; 🏇	Horse Racing
(char-name '|:horse_racing:| (integer->char #x1F3C7))
; 🏈	American Football
(char-name '|:football:| (integer->char #x1F3C8))
; 🏉	Rugby Football
(char-name '|:rugby_football:| (integer->char #x1F3C9))
; 🏊	Swimmer
(char-name '|:swimmer:| (integer->char #x1F3CA))
; 🏠	House Building
(char-name '|:house:| (integer->char #x1F3E0))
; 🏡	House With Garden
(char-name '|:house_with_garden:| (integer->char #x1F3E1))
; 🏢	Office Building
(char-name '|:office:| (integer->char #x1F3E2))
; 🏣	Japanese Post Office
(char-name '|:post_office:| (integer->char #x1F3E3))
; 🏤	European Post Office
(char-name '|:european_post_office:| (integer->char #x1F3E4))
; 🏥	Hospital
(char-name '|:hospital:| (integer->char #x1F3E5))
; 🏦	Bank
(char-name '|:bank:| (integer->char #x1F3E6))
; 🏧	Automated Teller Machine
(char-name '|:atm:| (integer->char #x1F3E7))
; 🏨	Hotel
(char-name '|:hotel:| (integer->char #x1F3E8))
; 🏩	Love Hotel
(char-name '|:love_hotel:| (integer->char #x1F3E9))
; 🏪	Convenience Store
(char-name '|:convenience_store:| (integer->char #x1F3EA))
; 🏫	School
(char-name '|:school:| (integer->char #x1F3EB))
; 🏬	Department Store
(char-name '|:department_store:| (integer->char #x1F3EC))
; 🏭	Factory
(char-name '|:factory:| (integer->char #x1F3ED))
; 🏮	Izakaya Lantern
(char-name '|:izakaya_lantern:| (integer->char #x1F3EE))
; 🏯	Japanese Castle
(char-name '|:japanese_castle:| (integer->char #x1F3EF))
; 🏰	European Castle
(char-name '|:european_castle:| (integer->char #x1F3F0))
; 🏻	Emoji Modifier Fitzpatrick Type-1-2
(char-name '|:skin-tone-2:| (integer->char #x1F3FB))
; 🏼	Emoji Modifier Fitzpatrick Type-3
(char-name '|:skin-tone-3:| (integer->char #x1F3FC))
; 🏽	Emoji Modifier Fitzpatrick Type-4
(char-name '|:skin-tone-4:| (integer->char #x1F3FD))
; 🏾	Emoji Modifier Fitzpatrick Type-5
(char-name '|:skin-tone-5:| (integer->char #x1F3FE))
; 🏿	Emoji Modifier Fitzpatrick Type-6
(char-name '|:skin-tone-6:| (integer->char #x1F3FF))
; 🐀	Rat
(char-name '|:rat:| (integer->char #x1F400))
; 🐁	Mouse
(char-name '|:mouse2:| (integer->char #x1F401))
; 🐂	Ox
(char-name '|:ox:| (integer->char #x1F402))
; 🐃	Water Buffalo
(char-name '|:water_buffalo:| (integer->char #x1F403))
; 🐄	Cow
(char-name '|:cow2:| (integer->char #x1F404))
; 🐅	Tiger
(char-name '|:tiger2:| (integer->char #x1F405))
; 🐆	Leopard
(char-name '|:leopard:| (integer->char #x1F406))
; 🐇	Rabbit
(char-name '|:rabbit2:| (integer->char #x1F407))
; 🐈	Cat
(char-name '|:cat2:| (integer->char #x1F408))
; 🐉	Dragon
(char-name '|:dragon:| (integer->char #x1F409))
; 🐊	Crocodile
(char-name '|:crocodile:| (integer->char #x1F40A))
; 🐋	Whale
(char-name '|:whale2:| (integer->char #x1F40B))
; 🐌	Snail
(char-name '|:snail:| (integer->char #x1F40C))
; 🐍	Snake
(char-name '|:snake:| (integer->char #x1F40D))
; 🐎	Horse
(char-name '|:racehorse:| (integer->char #x1F40E))
; 🐏	Ram
(char-name '|:ram:| (integer->char #x1F40F))
; 🐐	Goat
(char-name '|:goat:| (integer->char #x1F410))
; 🐑	Sheep
(char-name '|:sheep:| (integer->char #x1F411))
; 🐒	Monkey
(char-name '|:monkey:| (integer->char #x1F412))
; 🐓	Rooster
(char-name '|:rooster:| (integer->char #x1F413))
; 🐔	Chicken
(char-name '|:chicken:| (integer->char #x1F414))
; 🐕	Dog
(char-name '|:dog2:| (integer->char #x1F415))
; 🐖	Pig
(char-name '|:pig2:| (integer->char #x1F416))
; 🐗	Boar
(char-name '|:boar:| (integer->char #x1F417))
; 🐘	Elephant
(char-name '|:elephant:| (integer->char #x1F418))
; 🐙	Octopus
(char-name '|:octopus:| (integer->char #x1F419))
; 🐚	Spiral Shell
(char-name '|:shell:| (integer->char #x1F41A))
; 🐛	Bug
(char-name '|:bug:| (integer->char #x1F41B))
; 🐜	Ant
(char-name '|:ant:| (integer->char #x1F41C))
; 🐝	Honeybee
(char-name '|:bee:| (integer->char #x1F41D))
; 🐞	Lady Beetle
(char-name '|:beetle:| (integer->char #x1F41E))
; 🐟	Fish
(char-name '|:fish:| (integer->char #x1F41F))
; 🐠	Tropical Fish
(char-name '|:tropical_fish:| (integer->char #x1F420))
; 🐡	Blowfish
(char-name '|:blowfish:| (integer->char #x1F421))
; 🐢	Turtle
(char-name '|:turtle:| (integer->char #x1F422))
; 🐣	Hatching Chick
(char-name '|:hatching_chick:| (integer->char #x1F423))
; 🐤	Baby Chick
(char-name '|:baby_chick:| (integer->char #x1F424))
; 🐥	Front-Facing Baby Chick
(char-name '|:hatched_chick:| (integer->char #x1F425))
; 🐦	Bird
(char-name '|:bird:| (integer->char #x1F426))
; 🐧	Penguin
(char-name '|:penguin:| (integer->char #x1F427))
; 🐨	Koala
(char-name '|:koala:| (integer->char #x1F428))
; 🐩	Poodle
(char-name '|:poodle:| (integer->char #x1F429))
; 🐪	Dromedary Camel
(char-name '|:dromedary_camel:| (integer->char #x1F42A))
; 🐫	Bactrian Camel
(char-name '|:camel:| (integer->char #x1F42B))
; 🐬	Dolphin
(char-name '|:dolphin:| (integer->char #x1F42C))
; 🐭	Mouse Face
(char-name '|:mouse:| (integer->char #x1F42D))
; 🐮	Cow Face
(char-name '|:cow:| (integer->char #x1F42E))
; 🐯	Tiger Face
(char-name '|:tiger:| (integer->char #x1F42F))
; 🐰	Rabbit Face
(char-name '|:rabbit:| (integer->char #x1F430))
; 🐱	Cat Face
(char-name '|:cat:| (integer->char #x1F431))
; 🐲	Dragon Face
(char-name '|:dragon_face:| (integer->char #x1F432))
; 🐳	Spouting Whale
(char-name '|:whale:| (integer->char #x1F433))
; 🐴	Horse Face
(char-name '|:horse:| (integer->char #x1F434))
; 🐵	Monkey Face
(char-name '|:monkey_face:| (integer->char #x1F435))
; 🐶	Dog Face
(char-name '|:dog:| (integer->char #x1F436))
; 🐷	Pig Face
(char-name '|:pig:| (integer->char #x1F437))
; 🐸	Frog Face
(char-name '|:frog:| (integer->char #x1F438))
; 🐹	Hamster Face
(char-name '|:hamster:| (integer->char #x1F439))
; 🐺	Wolf Face
(char-name '|:wolf:| (integer->char #x1F43A))
; 🐻	Bear Face
(char-name '|:bear:| (integer->char #x1F43B))
; 🐼	Panda Face
(char-name '|:panda_face:| (integer->char #x1F43C))
; 🐽	Pig Nose
(char-name '|:pig_nose:| (integer->char #x1F43D))
; 🐾	Paw Prints
(char-name '|:feet:| (integer->char #x1F43E))
; 👀	Eyes
(char-name '|:eyes:| (integer->char #x1F440))
; 👂	Ear
(char-name '|:ear:| (integer->char #x1F442))
; 👃	Nose
(char-name '|:nose:| (integer->char #x1F443))
; 👄	Mouth
(char-name '|:lips:| (integer->char #x1F444))
; 👅	Tongue
(char-name '|:tongue:| (integer->char #x1F445))
; 👆	White Up Pointing Backhand Index
(char-name '|:point_up_2:| (integer->char #x1F446))
; 👇	White Down Pointing Backhand Index
(char-name '|:point_down:| (integer->char #x1F447))
; 👈	White Left Pointing Backhand Index
(char-name '|:point_left:| (integer->char #x1F448))
; 👉	White Right Pointing Backhand Index
(char-name '|:point_right:| (integer->char #x1F449))
; 👊	Fisted Hand Sign
(char-name '|:facepunch:| (integer->char #x1F44A))
; 👋	Waving Hand Sign
(char-name '|:wave:| (integer->char #x1F44B))
; 👌	Ok Hand Sign
(char-name '|:ok_hand:| (integer->char #x1F44C))
; 👍	Thumbs Up Sign
(char-name '|:+1:| (integer->char #x1F44D))
; 👎	Thumbs Down Sign
(char-name '|:-1:| (integer->char #x1F44E))
; 👏	Clapping Hands Sign
(char-name '|:clap:| (integer->char #x1F44F))
; 👐	Open Hands Sign
(char-name '|:open_hands:| (integer->char #x1F450))
; 👑	Crown
(char-name '|:crown:| (integer->char #x1F451))
; 👒	Womans Hat
(char-name '|:womans_hat:| (integer->char #x1F452))
; 👓	Eyeglasses
(char-name '|:eyeglasses:| (integer->char #x1F453))
; 👔	Necktie
(char-name '|:necktie:| (integer->char #x1F454))
; 👕	T-Shirt
(char-name '|:shirt:| (integer->char #x1F455))
; 👖	Jeans
(char-name '|:jeans:| (integer->char #x1F456))
; 👗	Dress
(char-name '|:dress:| (integer->char #x1F457))
; 👘	Kimono
(char-name '|:kimono:| (integer->char #x1F458))
; 👙	Bikini
(char-name '|:bikini:| (integer->char #x1F459))
; 👚	Womans Clothes
(char-name '|:womans_clothes:| (integer->char #x1F45A))
; 👛	Purse
(char-name '|:purse:| (integer->char #x1F45B))
; 👜	Handbag
(char-name '|:handbag:| (integer->char #x1F45C))
; 👝	Pouch
(char-name '|:pouch:| (integer->char #x1F45D))
; 👞	Mans Shoe
(char-name '|:mans_shoe:| (integer->char #x1F45E))
; 👟	Athletic Shoe
(char-name '|:athletic_shoe:| (integer->char #x1F45F))
; 👠	High-Heeled Shoe
(char-name '|:high_heel:| (integer->char #x1F460))
; 👡	Womans Sandal
(char-name '|:sandal:| (integer->char #x1F461))
; 👢	Womans Boots
(char-name '|:boot:| (integer->char #x1F462))
; 👣	Footprints
(char-name '|:footprints:| (integer->char #x1F463))
; 👤	Bust In Silhouette
(char-name '|:bust_in_silhouette:| (integer->char #x1F464))
; 👥	Busts In Silhouette
(char-name '|:busts_in_silhouette:| (integer->char #x1F465))
; 👦	Boy
(char-name '|:boy:| (integer->char #x1F466))
; 👧	Girl
(char-name '|:girl:| (integer->char #x1F467))
; 👨	Man
(char-name '|:man:| (integer->char #x1F468))
; 👩	Woman
(char-name '|:woman:| (integer->char #x1F469))
; 👪	Family
(char-name '|:family:| (integer->char #x1F46A))
; 👫	Man And Woman Holding Hands
(char-name '|:couple:| (integer->char #x1F46B))
; 👬	Two Men Holding Hands
(char-name '|:two_men_holding_hands:| (integer->char #x1F46C))
; 👭	Two Women Holding Hands
(char-name '|:two_women_holding_hands:| (integer->char #x1F46D))
; 👮	Police Officer
(char-name '|:cop:| (integer->char #x1F46E))
; 👯	Woman With Bunny Ears
(char-name '|:dancers:| (integer->char #x1F46F))
; 👰	Bride With Veil
(char-name '|:bride_with_veil:| (integer->char #x1F470))
; 👱	Person With Blond Hair
(char-name '|:person_with_blond_hair:| (integer->char #x1F471))
; 👲	Man With Gua Pi Mao
(char-name '|:man_with_gua_pi_mao:| (integer->char #x1F472))
; 👳	Man With Turban
(char-name '|:man_with_turban:| (integer->char #x1F473))
; 👴	Older Man
(char-name '|:older_man:| (integer->char #x1F474))
; 👵	Older Woman
(char-name '|:older_woman:| (integer->char #x1F475))
; 👶	Baby
(char-name '|:baby:| (integer->char #x1F476))
; 👷	Construction Worker
(char-name '|:construction_worker:| (integer->char #x1F477))
; 👸	Princess
(char-name '|:princess:| (integer->char #x1F478))
; 👹	Japanese Ogre
(char-name '|:japanese_ogre:| (integer->char #x1F479))
; 👺	Japanese Goblin
(char-name '|:japanese_goblin:| (integer->char #x1F47A))
; 👻	Ghost
(char-name '|:ghost:| (integer->char #x1F47B))
; 👼	Baby Angel
(char-name '|:angel:| (integer->char #x1F47C))
; 👽	Extraterrestrial Alien
(char-name '|:alien:| (integer->char #x1F47D))
; 👾	Alien Monster
(char-name '|:space_invader:| (integer->char #x1F47E))
; 👿	Imp
(char-name '|:imp:| (integer->char #x1F47F))
; 💀	Skull
(char-name '|:skull:| (integer->char #x1F480))
; 💁	Information Desk Person
(char-name '|:information_desk_person:| (integer->char #x1F481))
; 💂	Guardsman
(char-name '|:guardsman:| (integer->char #x1F482))
; 💃	Dancer
(char-name '|:dancer:| (integer->char #x1F483))
; 💄	Lipstick
(char-name '|:lipstick:| (integer->char #x1F484))
; 💅	Nail Polish
(char-name '|:nail_care:| (integer->char #x1F485))
; 💆	Face Massage
(char-name '|:massage:| (integer->char #x1F486))
; 💇	Haircut
(char-name '|:haircut:| (integer->char #x1F487))
; 💈	Barber Pole
(char-name '|:barber:| (integer->char #x1F488))
; 💉	Syringe
(char-name '|:syringe:| (integer->char #x1F489))
; 💊	Pill
(char-name '|:pill:| (integer->char #x1F48A))
; 💋	Kiss Mark
(char-name '|:kiss:| (integer->char #x1F48B))
; 💌	Love Letter
(char-name '|:love_letter:| (integer->char #x1F48C))
; 💍	Ring
(char-name '|:ring:| (integer->char #x1F48D))
; 💎	Gem Stone
(char-name '|:gem:| (integer->char #x1F48E))
; 💏	Kiss
(char-name '|:couplekiss:| (integer->char #x1F48F))
; 💐	Bouquet
(char-name '|:bouquet:| (integer->char #x1F490))
; 💑	Couple With Heart
(char-name '|:couple_with_heart:| (integer->char #x1F491))
; 💒	Wedding
(char-name '|:wedding:| (integer->char #x1F492))
; 💓	Beating Heart
(char-name '|:heartbeat:| (integer->char #x1F493))
; 💔	Broken Heart
(char-name '|:broken_heart:| (integer->char #x1F494))
; 💕	Two Hearts
(char-name '|:two_hearts:| (integer->char #x1F495))
; 💖	Sparkling Heart
(char-name '|:sparkling_heart:| (integer->char #x1F496))
; 💗	Growing Heart
(char-name '|:heartpulse:| (integer->char #x1F497))
; 💘	Heart With Arrow
(char-name '|:cupid:| (integer->char #x1F498))
; 💙	Blue Heart
(char-name '|:blue_heart:| (integer->char #x1F499))
; 💚	Green Heart
(char-name '|:green_heart:| (integer->char #x1F49A))
; 💛	Yellow Heart
(char-name '|:yellow_heart:| (integer->char #x1F49B))
; 💜	Purple Heart
(char-name '|:purple_heart:| (integer->char #x1F49C))
; 💝	Heart With Ribbon
(char-name '|:gift_heart:| (integer->char #x1F49D))
; 💞	Revolving Hearts
(char-name '|:revolving_hearts:| (integer->char #x1F49E))
; 💟	Heart Decoration
(char-name '|:heart_decoration:| (integer->char #x1F49F))
; 💠	Diamond Shape With A Dot Inside
(char-name '|:diamond_shape_with_a_dot_inside:| (integer->char #x1F4A0))
; 💡	Electric Light Bulb
(char-name '|:bulb:| (integer->char #x1F4A1))
; 💢	Anger Symbol
(char-name '|:anger:| (integer->char #x1F4A2))
; 💣	Bomb
(char-name '|:bomb:| (integer->char #x1F4A3))
; 💤	Sleeping Symbol
(char-name '|:zzz:| (integer->char #x1F4A4))
; 💥	Collision Symbol
(char-name '|:boom:| (integer->char #x1F4A5))
; 💦	Splashing Sweat Symbol
(char-name '|:sweat_drops:| (integer->char #x1F4A6))
; 💧	Droplet
(char-name '|:droplet:| (integer->char #x1F4A7))
; 💨	Dash Symbol
(char-name '|:dash:| (integer->char #x1F4A8))
; 💩	Pile Of Poo
(char-name '|:hankey:| (integer->char #x1F4A9))
; 💪	Flexed Biceps
(char-name '|:muscle:| (integer->char #x1F4AA))
; 💫	Dizzy Symbol
(char-name '|:dizzy:| (integer->char #x1F4AB))
; 💬	Speech Balloon
(char-name '|:speech_balloon:| (integer->char #x1F4AC))
; 💭	Thought Balloon
(char-name '|:thought_balloon:| (integer->char #x1F4AD))
; 💮	White Flower
(char-name '|:white_flower:| (integer->char #x1F4AE))
; 💯	Hundred Points Symbol
(char-name '|:100:| (integer->char #x1F4AF))
; 💰	Money Bag
(char-name '|:moneybag:| (integer->char #x1F4B0))
; 💱	Currency Exchange
(char-name '|:currency_exchange:| (integer->char #x1F4B1))
; 💲	Heavy Dollar Sign
(char-name '|:heavy_dollar_sign:| (integer->char #x1F4B2))
; 💳	Credit Card
(char-name '|:credit_card:| (integer->char #x1F4B3))
; 💴	Banknote With Yen Sign
(char-name '|:yen:| (integer->char #x1F4B4))
; 💵	Banknote With Dollar Sign
(char-name '|:dollar:| (integer->char #x1F4B5))
; 💶	Banknote With Euro Sign
(char-name '|:euro:| (integer->char #x1F4B6))
; 💷	Banknote With Pound Sign
(char-name '|:pound:| (integer->char #x1F4B7))
; 💸	Money With Wings
(char-name '|:money_with_wings:| (integer->char #x1F4B8))
; 💹	Chart With Upwards Trend And Yen Sign
(char-name '|:chart:| (integer->char #x1F4B9))
; 💺	Seat
(char-name '|:seat:| (integer->char #x1F4BA))
; 💻	Personal Computer
(char-name '|:computer:| (integer->char #x1F4BB))
; 💼	Briefcase
(char-name '|:briefcase:| (integer->char #x1F4BC))
; 💽	Minidisc
(char-name '|:minidisc:| (integer->char #x1F4BD))
; 💾	Floppy Disk
(char-name '|:floppy_disk:| (integer->char #x1F4BE))
; 💿	Optical Disc
(char-name '|:cd:| (integer->char #x1F4BF))
; 📀	Dvd
(char-name '|:dvd:| (integer->char #x1F4C0))
; 📁	File Folder
(char-name '|:file_folder:| (integer->char #x1F4C1))
; 📂	Open File Folder
(char-name '|:open_file_folder:| (integer->char #x1F4C2))
; 📃	Page With Curl
(char-name '|:page_with_curl:| (integer->char #x1F4C3))
; 📄	Page Facing Up
(char-name '|:page_facing_up:| (integer->char #x1F4C4))
; 📅	Calendar
(char-name '|:date:| (integer->char #x1F4C5))
; 📆	Tear-Off Calendar
(char-name '|:calendar:| (integer->char #x1F4C6))
; 📇	Card Index
(char-name '|:card_index:| (integer->char #x1F4C7))
; 📈	Chart With Upwards Trend
(char-name '|:chart_with_upwards_trend:| (integer->char #x1F4C8))
; 📉	Chart With Downwards Trend
(char-name '|:chart_with_downwards_trend:| (integer->char #x1F4C9))
; 📊	Bar Chart
(char-name '|:bar_chart:| (integer->char #x1F4CA))
; 📋	Clipboard
(char-name '|:clipboard:| (integer->char #x1F4CB))
; 📌	Pushpin
(char-name '|:pushpin:| (integer->char #x1F4CC))
; 📍	Round Pushpin
(char-name '|:round_pushpin:| (integer->char #x1F4CD))
; 📎	Paperclip
(char-name '|:paperclip:| (integer->char #x1F4CE))
; 📏	Straight Ruler
(char-name '|:straight_ruler:| (integer->char #x1F4CF))
; 📐	Triangular Ruler
(char-name '|:triangular_ruler:| (integer->char #x1F4D0))
; 📑	Bookmark Tabs
(char-name '|:bookmark_tabs:| (integer->char #x1F4D1))
; 📒	Ledger
(char-name '|:ledger:| (integer->char #x1F4D2))
; 📓	Notebook
(char-name '|:notebook:| (integer->char #x1F4D3))
; 📔	Notebook With Decorative Cover
(char-name '|:notebook_with_decorative_cover:| (integer->char #x1F4D4))
; 📕	Closed Book
(char-name '|:closed_book:| (integer->char #x1F4D5))
; 📖	Open Book
(char-name '|:book:| (integer->char #x1F4D6))
; 📗	Green Book
(char-name '|:green_book:| (integer->char #x1F4D7))
; 📘	Blue Book
(char-name '|:blue_book:| (integer->char #x1F4D8))
; 📙	Orange Book
(char-name '|:orange_book:| (integer->char #x1F4D9))
; 📚	Books
(char-name '|:books:| (integer->char #x1F4DA))
; 📛	Name Badge
(char-name '|:name_badge:| (integer->char #x1F4DB))
; 📜	Scroll
(char-name '|:scroll:| (integer->char #x1F4DC))
; 📝	Memo
(char-name '|:memo:| (integer->char #x1F4DD))
; 📞	Telephone Receiver
(char-name '|:telephone_receiver:| (integer->char #x1F4DE))
; 📟	Pager
(char-name '|:pager:| (integer->char #x1F4DF))
; 📠	Fax Machine
(char-name '|:fax:| (integer->char #x1F4E0))
; 📡	Satellite Antenna
(char-name '|:satellite:| (integer->char #x1F4E1))
; 📢	Public Address Loudspeaker
(char-name '|:loudspeaker:| (integer->char #x1F4E2))
; 📣	Cheering Megaphone
(char-name '|:mega:| (integer->char #x1F4E3))
; 📤	Outbox Tray
(char-name '|:outbox_tray:| (integer->char #x1F4E4))
; 📥	Inbox Tray
(char-name '|:inbox_tray:| (integer->char #x1F4E5))
; 📦	Package
(char-name '|:package:| (integer->char #x1F4E6))
; 📧	E-Mail Symbol
(char-name '|:e-mail:| (integer->char #x1F4E7))
; 📨	Incoming Envelope
(char-name '|:incoming_envelope:| (integer->char #x1F4E8))
; 📩	Envelope With Downwards Arrow Above
(char-name '|:envelope_with_arrow:| (integer->char #x1F4E9))
; 📪	Closed Mailbox With Lowered Flag
(char-name '|:mailbox_closed:| (integer->char #x1F4EA))
; 📫	Closed Mailbox With Raised Flag
(char-name '|:mailbox:| (integer->char #x1F4EB))
; 📬	Open Mailbox With Raised Flag
(char-name '|:mailbox_with_mail:| (integer->char #x1F4EC))
; 📭	Open Mailbox With Lowered Flag
(char-name '|:mailbox_with_no_mail:| (integer->char #x1F4ED))
; 📮	Postbox
(char-name '|:postbox:| (integer->char #x1F4EE))
; 📯	Postal Horn
(char-name '|:postal_horn:| (integer->char #x1F4EF))
; 📰	Newspaper
(char-name '|:newspaper:| (integer->char #x1F4F0))
; 📱	Mobile Phone
(char-name '|:iphone:| (integer->char #x1F4F1))
; 📲	Mobile Phone With Rightwards Arrow At Left
(char-name '|:calling:| (integer->char #x1F4F2))
; 📳	Vibration Mode
(char-name '|:vibration_mode:| (integer->char #x1F4F3))
; 📴	Mobile Phone Off
(char-name '|:mobile_phone_off:| (integer->char #x1F4F4))
; 📵	No Mobile Phones
(char-name '|:no_mobile_phones:| (integer->char #x1F4F5))
; 📶	Antenna With Bars
(char-name '|:signal_strength:| (integer->char #x1F4F6))
; 📷	Camera
(char-name '|:camera:| (integer->char #x1F4F7))
; 📹	Video Camera
(char-name '|:video_camera:| (integer->char #x1F4F9))
; 📺	Television
(char-name '|:tv:| (integer->char #x1F4FA))
; 📻	Radio
(char-name '|:radio:| (integer->char #x1F4FB))
; 📼	Videocassette
(char-name '|:vhs:| (integer->char #x1F4FC))
; 🔀	Twisted Rightwards Arrows
(char-name '|:twisted_rightwards_arrows:| (integer->char #x1F500))
; 🔁	Clockwise Rightwards And Leftwards Open Circle Arrows
(char-name '|:repeat:| (integer->char #x1F501))
; 🔂	Clockwise Rightwards And Leftwards Open Circle Arrows With Circled One Overlay
(char-name '|:repeat_one:| (integer->char #x1F502))
; 🔃	Clockwise Downwards And Upwards Open Circle Arrows
(char-name '|:arrows_clockwise:| (integer->char #x1F503))
; 🔄	Anticlockwise Downwards And Upwards Open Circle Arrows
(char-name '|:arrows_counterclockwise:| (integer->char #x1F504))
; 🔅	Low Brightness Symbol
(char-name '|:low_brightness:| (integer->char #x1F505))
; 🔆	High Brightness Symbol
(char-name '|:high_brightness:| (integer->char #x1F506))
; 🔇	Speaker With Cancellation Stroke
(char-name '|:mute:| (integer->char #x1F507))
; 🔈	Speaker
(char-name '|:speaker:| (integer->char #x1F508))
; 🔉	Speaker With One Sound Wave
(char-name '|:sound:| (integer->char #x1F509))
; 🔊	Speaker With Three Sound Waves
(char-name '|:loud_sound:| (integer->char #x1F50A))
; 🔋	Battery
(char-name '|:battery:| (integer->char #x1F50B))
; 🔌	Electric Plug
(char-name '|:electric_plug:| (integer->char #x1F50C))
; 🔍	Left-Pointing Magnifying Glass
(char-name '|:mag:| (integer->char #x1F50D))
; 🔎	Right-Pointing Magnifying Glass
(char-name '|:mag_right:| (integer->char #x1F50E))
; 🔏	Lock With Ink Pen
(char-name '|:lock_with_ink_pen:| (integer->char #x1F50F))
; 🔐	Closed Lock With Key
(char-name '|:closed_lock_with_key:| (integer->char #x1F510))
; 🔑	Key
(char-name '|:key:| (integer->char #x1F511))
; 🔒	Lock
(char-name '|:lock:| (integer->char #x1F512))
; 🔓	Open Lock
(char-name '|:unlock:| (integer->char #x1F513))
; 🔔	Bell
(char-name '|:bell:| (integer->char #x1F514))
; 🔕	Bell With Cancellation Stroke
(char-name '|:no_bell:| (integer->char #x1F515))
; 🔖	Bookmark
(char-name '|:bookmark:| (integer->char #x1F516))
; 🔗	Link Symbol
(char-name '|:link:| (integer->char #x1F517))
; 🔘	Radio Button
(char-name '|:radio_button:| (integer->char #x1F518))
; 🔙	Back With Leftwards Arrow Above
(char-name '|:back:| (integer->char #x1F519))
; 🔚	End With Leftwards Arrow Above
(char-name '|:end:| (integer->char #x1F51A))
; 🔛	On With Exclamation Mark With Left Right Arrow Above
(char-name '|:on:| (integer->char #x1F51B))
; 🔜	Soon With Rightwards Arrow Above
(char-name '|:soon:| (integer->char #x1F51C))
; 🔝	Top With Upwards Arrow Above
(char-name '|:top:| (integer->char #x1F51D))
; 🔞	No One Under Eighteen Symbol
(char-name '|:underage:| (integer->char #x1F51E))
; 🔟	Keycap Ten
(char-name '|:keycap_ten:| (integer->char #x1F51F))
; 🔠	Input Symbol For Latin Capital Letters
(char-name '|:capital_abcd:| (integer->char #x1F520))
; 🔡	Input Symbol For Latin Small Letters
(char-name '|:abcd:| (integer->char #x1F521))
; 🔢	Input Symbol For Numbers
(char-name '|:1234:| (integer->char #x1F522))
; 🔣	Input Symbol For Symbols
(char-name '|:symbols:| (integer->char #x1F523))
; 🔤	Input Symbol For Latin Letters
(char-name '|:abc:| (integer->char #x1F524))
; 🔥	Fire
(char-name '|:fire:| (integer->char #x1F525))
; 🔦	Electric Torch
(char-name '|:flashlight:| (integer->char #x1F526))
; 🔧	Wrench
(char-name '|:wrench:| (integer->char #x1F527))
; 🔨	Hammer
(char-name '|:hammer:| (integer->char #x1F528))
; 🔩	Nut And Bolt
(char-name '|:nut_and_bolt:| (integer->char #x1F529))
; 🔪	Hocho
(char-name '|:hocho:| (integer->char #x1F52A))
; 🔫	Pistol
(char-name '|:gun:| (integer->char #x1F52B))
; 🔬	Microscope
(char-name '|:microscope:| (integer->char #x1F52C))
; 🔭	Telescope
(char-name '|:telescope:| (integer->char #x1F52D))
; 🔮	Crystal Ball
(char-name '|:crystal_ball:| (integer->char #x1F52E))
; 🔯	Six Pointed Star With Middle Dot
(char-name '|:six_pointed_star:| (integer->char #x1F52F))
; 🔰	Japanese Symbol For Beginner
(char-name '|:beginner:| (integer->char #x1F530))
; 🔱	Trident Emblem
(char-name '|:trident:| (integer->char #x1F531))
; 🔲	Black Square Button
(char-name '|:black_square_button:| (integer->char #x1F532))
; 🔳	White Square Button
(char-name '|:white_square_button:| (integer->char #x1F533))
; 🔴	Large Red Circle
(char-name '|:red_circle:| (integer->char #x1F534))
; 🔵	Large Blue Circle
(char-name '|:large_blue_circle:| (integer->char #x1F535))
; 🔶	Large Orange Diamond
(char-name '|:large_orange_diamond:| (integer->char #x1F536))
; 🔷	Large Blue Diamond
(char-name '|:large_blue_diamond:| (integer->char #x1F537))
; 🔸	Small Orange Diamond
(char-name '|:small_orange_diamond:| (integer->char #x1F538))
; 🔹	Small Blue Diamond
(char-name '|:small_blue_diamond:| (integer->char #x1F539))
; 🔺	Up-Pointing Red Triangle
(char-name '|:small_red_triangle:| (integer->char #x1F53A))
; 🔻	Down-Pointing Red Triangle
(char-name '|:small_red_triangle_down:| (integer->char #x1F53B))
; 🔼	Up-Pointing Small Red Triangle
(char-name '|:arrow_up_small:| (integer->char #x1F53C))
; 🔽	Down-Pointing Small Red Triangle
(char-name '|:arrow_down_small:| (integer->char #x1F53D))
; 🕐	Clock Face One Oclock
(char-name '|:clock1:| (integer->char #x1F550))
; 🕑	Clock Face Two Oclock
(char-name '|:clock2:| (integer->char #x1F551))
; 🕒	Clock Face Three Oclock
(char-name '|:clock3:| (integer->char #x1F552))
; 🕓	Clock Face Four Oclock
(char-name '|:clock4:| (integer->char #x1F553))
; 🕔	Clock Face Five Oclock
(char-name '|:clock5:| (integer->char #x1F554))
; 🕕	Clock Face Six Oclock
(char-name '|:clock6:| (integer->char #x1F555))
; 🕖	Clock Face Seven Oclock
(char-name '|:clock7:| (integer->char #x1F556))
; 🕗	Clock Face Eight Oclock
(char-name '|:clock8:| (integer->char #x1F557))
; 🕘	Clock Face Nine Oclock
(char-name '|:clock9:| (integer->char #x1F558))
; 🕙	Clock Face Ten Oclock
(char-name '|:clock10:| (integer->char #x1F559))
; 🕚	Clock Face Eleven Oclock
(char-name '|:clock11:| (integer->char #x1F55A))
; 🕛	Clock Face Twelve Oclock
(char-name '|:clock12:| (integer->char #x1F55B))
; 🕜	Clock Face One-Thirty
(char-name '|:clock130:| (integer->char #x1F55C))
; 🕝	Clock Face Two-Thirty
(char-name '|:clock230:| (integer->char #x1F55D))
; 🕞	Clock Face Three-Thirty
(char-name '|:clock330:| (integer->char #x1F55E))
; 🕟	Clock Face Four-Thirty
(char-name '|:clock430:| (integer->char #x1F55F))
; 🕠	Clock Face Five-Thirty
(char-name '|:clock530:| (integer->char #x1F560))
; 🕡	Clock Face Six-Thirty
(char-name '|:clock630:| (integer->char #x1F561))
; 🕢	Clock Face Seven-Thirty
(char-name '|:clock730:| (integer->char #x1F562))
; 🕣	Clock Face Eight-Thirty
(char-name '|:clock830:| (integer->char #x1F563))
; 🕤	Clock Face Nine-Thirty
(char-name '|:clock930:| (integer->char #x1F564))
; 🕥	Clock Face Ten-Thirty
(char-name '|:clock1030:| (integer->char #x1F565))
; 🕦	Clock Face Eleven-Thirty
(char-name '|:clock1130:| (integer->char #x1F566))
; 🕧	Clock Face Twelve-Thirty
(char-name '|:clock1230:| (integer->char #x1F567))
; 🗻	Mount Fuji
(char-name '|:mount_fuji:| (integer->char #x1F5FB))
; 🗼	Tokyo Tower
(char-name '|:tokyo_tower:| (integer->char #x1F5FC))
; 🗽	Statue Of Liberty
(char-name '|:statue_of_liberty:| (integer->char #x1F5FD))
; 🗾	Silhouette Of Japan
(char-name '|:japan:| (integer->char #x1F5FE))
; 🗿	Moyai
(char-name '|:moyai:| (integer->char #x1F5FF))
; 😀	Grinning Face
(char-name '|:grinning:| (integer->char #x1F600))
; 😁	Grinning Face With Smiling Eyes
(char-name '|:grin:| (integer->char #x1F601))
; 😂	Face With Tears Of Joy
(char-name '|:joy:| (integer->char #x1F602))
; 😃	Smiling Face With Open Mouth
(char-name '|:smiley:| (integer->char #x1F603))
; 😄	Smiling Face With Open Mouth And Smiling Eyes
(char-name '|:smile:| (integer->char #x1F604))
; 😅	Smiling Face With Open Mouth And Cold Sweat
(char-name '|:sweat_smile:| (integer->char #x1F605))
; 😆	Smiling Face With Open Mouth And Tightly-Closed Eyes
(char-name '|:laughing:| (integer->char #x1F606))
; 😇	Smiling Face With Halo
(char-name '|:innocent:| (integer->char #x1F607))
; 😈	Smiling Face With Horns
(char-name '|:smiling_imp:| (integer->char #x1F608))
; 😉	Winking Face
(char-name '|:wink:| (integer->char #x1F609))
; 😊	Smiling Face With Smiling Eyes
(char-name '|:blush:| (integer->char #x1F60A))
; 😋	Face Savouring Delicious Food
(char-name '|:yum:| (integer->char #x1F60B))
; 😌	Relieved Face
(char-name '|:relieved:| (integer->char #x1F60C))
; 😍	Smiling Face With Heart-Shaped Eyes
(char-name '|:heart_eyes:| (integer->char #x1F60D))
; 😎	Smiling Face With Sunglasses
(char-name '|:sunglasses:| (integer->char #x1F60E))
; 😏	Smirking Face
(char-name '|:smirk:| (integer->char #x1F60F))
; 😐	Neutral Face
(char-name '|:neutral_face:| (integer->char #x1F610))
; 😑	Expressionless Face
(char-name '|:expressionless:| (integer->char #x1F611))
; 😒	Unamused Face
(char-name '|:unamused:| (integer->char #x1F612))
; 😓	Face With Cold Sweat
(char-name '|:sweat:| (integer->char #x1F613))
; 😔	Pensive Face
(char-name '|:pensive:| (integer->char #x1F614))
; 😕	Confused Face
(char-name '|:confused:| (integer->char #x1F615))
; 😖	Confounded Face
(char-name '|:confounded:| (integer->char #x1F616))
; 😗	Kissing Face
(char-name '|:kissing:| (integer->char #x1F617))
; 😘	Face Throwing A Kiss
(char-name '|:kissing_heart:| (integer->char #x1F618))
; 😙	Kissing Face With Smiling Eyes
(char-name '|:kissing_smiling_eyes:| (integer->char #x1F619))
; 😚	Kissing Face With Closed Eyes
(char-name '|:kissing_closed_eyes:| (integer->char #x1F61A))
; 😛	Face With Stuck-Out Tongue
(char-name '|:stuck_out_tongue:| (integer->char #x1F61B))
; 😜	Face With Stuck-Out Tongue And Winking Eye
(char-name '|:stuck_out_tongue_winking_eye:| (integer->char #x1F61C))
; 😝	Face With Stuck-Out Tongue And Tightly-Closed Eyes
(char-name '|:stuck_out_tongue_closed_eyes:| (integer->char #x1F61D))
; 😞	Disappointed Face
(char-name '|:disappointed:| (integer->char #x1F61E))
; 😟	Worried Face
(char-name '|:worried:| (integer->char #x1F61F))
; 😠	Angry Face
(char-name '|:angry:| (integer->char #x1F620))
; 😡	Pouting Face
(char-name '|:rage:| (integer->char #x1F621))
; 😢	Crying Face
(char-name '|:cry:| (integer->char #x1F622))
; 😣	Persevering Face
(char-name '|:persevere:| (integer->char #x1F623))
; 😤	Face With Look Of Triumph
(char-name '|:triumph:| (integer->char #x1F624))
; 😥	Disappointed But Relieved Face
(char-name '|:disappointed_relieved:| (integer->char #x1F625))
; 😦	Frowning Face With Open Mouth
(char-name '|:frowning:| (integer->char #x1F626))
; 😧	Anguished Face
(char-name '|:anguished:| (integer->char #x1F627))
; 😨	Fearful Face
(char-name '|:fearful:| (integer->char #x1F628))
; 😩	Weary Face
(char-name '|:weary:| (integer->char #x1F629))
; 😪	Sleepy Face
(char-name '|:sleepy:| (integer->char #x1F62A))
; 😫	Tired Face
(char-name '|:tired_face:| (integer->char #x1F62B))
; 😬	Grimacing Face
(char-name '|:grimacing:| (integer->char #x1F62C))
; 😭	Loudly Crying Face
(char-name '|:sob:| (integer->char #x1F62D))
; 😮	Face With Open Mouth
(char-name '|:open_mouth:| (integer->char #x1F62E))
; 😯	Hushed Face
(char-name '|:hushed:| (integer->char #x1F62F))
; 😰	Face With Open Mouth And Cold Sweat
(char-name '|:cold_sweat:| (integer->char #x1F630))
; 😱	Face Screaming In Fear
(char-name '|:scream:| (integer->char #x1F631))
; 😲	Astonished Face
(char-name '|:astonished:| (integer->char #x1F632))
; 😳	Flushed Face
(char-name '|:flushed:| (integer->char #x1F633))
; 😴	Sleeping Face
(char-name '|:sleeping:| (integer->char #x1F634))
; 😵	Dizzy Face
(char-name '|:dizzy_face:| (integer->char #x1F635))
; 😶	Face Without Mouth
(char-name '|:no_mouth:| (integer->char #x1F636))
; 😷	Face With Medical Mask
(char-name '|:mask:| (integer->char #x1F637))
; 😸	Grinning Cat Face With Smiling Eyes
(char-name '|:smile_cat:| (integer->char #x1F638))
; 😹	Cat Face With Tears Of Joy
(char-name '|:joy_cat:| (integer->char #x1F639))
; 😺	Smiling Cat Face With Open Mouth
(char-name '|:smiley_cat:| (integer->char #x1F63A))
; 😻	Smiling Cat Face With Heart-Shaped Eyes
(char-name '|:heart_eyes_cat:| (integer->char #x1F63B))
; 😼	Cat Face With Wry Smile
(char-name '|:smirk_cat:| (integer->char #x1F63C))
; 😽	Kissing Cat Face With Closed Eyes
(char-name '|:kissing_cat:| (integer->char #x1F63D))
; 😾	Pouting Cat Face
(char-name '|:pouting_cat:| (integer->char #x1F63E))
; 😿	Crying Cat Face
(char-name '|:crying_cat_face:| (integer->char #x1F63F))
; 🙀	Weary Cat Face
(char-name '|:scream_cat:| (integer->char #x1F640))
; 🙅	Face With No Good Gesture
(char-name '|:no_good:| (integer->char #x1F645))
; 🙆	Face With Ok Gesture
(char-name '|:ok_woman:| (integer->char #x1F646))
; 🙇	Person Bowing Deeply
(char-name '|:bow:| (integer->char #x1F647))
; 🙈	See-No-Evil Monkey
(char-name '|:see_no_evil:| (integer->char #x1F648))
; 🙉	Hear-No-Evil Monkey
(char-name '|:hear_no_evil:| (integer->char #x1F649))
; 🙊	Speak-No-Evil Monkey
(char-name '|:speak_no_evil:| (integer->char #x1F64A))
; 🙋	Happy Person Raising One Hand
(char-name '|:raising_hand:| (integer->char #x1F64B))
; 🙌	Person Raising Both Hands In Celebration
(char-name '|:raised_hands:| (integer->char #x1F64C))
; 🙍	Person Frowning
(char-name '|:person_frowning:| (integer->char #x1F64D))
; 🙎	Person With Pouting Face
(char-name '|:person_with_pouting_face:| (integer->char #x1F64E))
; 🙏	Person With Folded Hands
(char-name '|:pray:| (integer->char #x1F64F))
; 🚀	Rocket
(char-name '|:rocket:| (integer->char #x1F680))
; 🚁	Helicopter
(char-name '|:helicopter:| (integer->char #x1F681))
; 🚂	Steam Locomotive
(char-name '|:steam_locomotive:| (integer->char #x1F682))
; 🚃	Railway Car
(char-name '|:railway_car:| (integer->char #x1F683))
; 🚄	High-Speed Train
(char-name '|:bullettrain_side:| (integer->char #x1F684))
; 🚅	High-Speed Train With Bullet Nose
(char-name '|:bullettrain_front:| (integer->char #x1F685))
; 🚆	Train
(char-name '|:train2:| (integer->char #x1F686))
; 🚇	Metro
(char-name '|:metro:| (integer->char #x1F687))
; 🚈	Light Rail
(char-name '|:light_rail:| (integer->char #x1F688))
; 🚉	Station
(char-name '|:station:| (integer->char #x1F689))
; 🚊	Tram
(char-name '|:tram:| (integer->char #x1F68A))
; 🚋	Tram Car
(char-name '|:train:| (integer->char #x1F68B))
; 🚌	Bus
(char-name '|:bus:| (integer->char #x1F68C))
; 🚍	Oncoming Bus
(char-name '|:oncoming_bus:| (integer->char #x1F68D))
; 🚎	Trolleybus
(char-name '|:trolleybus:| (integer->char #x1F68E))
; 🚏	Bus Stop
(char-name '|:busstop:| (integer->char #x1F68F))
; 🚐	Minibus
(char-name '|:minibus:| (integer->char #x1F690))
; 🚑	Ambulance
(char-name '|:ambulance:| (integer->char #x1F691))
; 🚒	Fire Engine
(char-name '|:fire_engine:| (integer->char #x1F692))
; 🚓	Police Car
(char-name '|:police_car:| (integer->char #x1F693))
; 🚔	Oncoming Police Car
(char-name '|:oncoming_police_car:| (integer->char #x1F694))
; 🚕	Taxi
(char-name '|:taxi:| (integer->char #x1F695))
; 🚖	Oncoming Taxi
(char-name '|:oncoming_taxi:| (integer->char #x1F696))
; 🚗	Automobile
(char-name '|:car:| (integer->char #x1F697))
; 🚘	Oncoming Automobile
(char-name '|:oncoming_automobile:| (integer->char #x1F698))
; 🚙	Recreational Vehicle
(char-name '|:blue_car:| (integer->char #x1F699))
; 🚚	Delivery Truck
(char-name '|:truck:| (integer->char #x1F69A))
; 🚛	Articulated Lorry
(char-name '|:articulated_lorry:| (integer->char #x1F69B))
; 🚜	Tractor
(char-name '|:tractor:| (integer->char #x1F69C))
; 🚝	Monorail
(char-name '|:monorail:| (integer->char #x1F69D))
; 🚞	Mountain Railway
(char-name '|:mountain_railway:| (integer->char #x1F69E))
; 🚟	Suspension Railway
(char-name '|:suspension_railway:| (integer->char #x1F69F))
; 🚠	Mountain Cableway
(char-name '|:mountain_cableway:| (integer->char #x1F6A0))
; 🚡	Aerial Tramway
(char-name '|:aerial_tramway:| (integer->char #x1F6A1))
; 🚢	Ship
(char-name '|:ship:| (integer->char #x1F6A2))
; 🚣	Rowboat
(char-name '|:rowboat:| (integer->char #x1F6A3))
; 🚤	Speedboat
(char-name '|:speedboat:| (integer->char #x1F6A4))
; 🚥	Horizontal Traffic Light
(char-name '|:traffic_light:| (integer->char #x1F6A5))
; 🚦	Vertical Traffic Light
(char-name '|:vertical_traffic_light:| (integer->char #x1F6A6))
; 🚧	Construction Sign
(char-name '|:construction:| (integer->char #x1F6A7))
; 🚨	Police Cars Revolving Light
(char-name '|:rotating_light:| (integer->char #x1F6A8))
; 🚩	Triangular Flag On Post
(char-name '|:triangular_flag_on_post:| (integer->char #x1F6A9))
; 🚪	Door
(char-name '|:door:| (integer->char #x1F6AA))
; 🚫	No Entry Sign
(char-name '|:no_entry_sign:| (integer->char #x1F6AB))
; 🚬	Smoking Symbol
(char-name '|:smoking:| (integer->char #x1F6AC))
; 🚭	No Smoking Symbol
(char-name '|:no_smoking:| (integer->char #x1F6AD))
; 🚮	Put Litter In Its Place Symbol
(char-name '|:put_litter_in_its_place:| (integer->char #x1F6AE))
; 🚯	Do Not Litter Symbol
(char-name '|:do_not_litter:| (integer->char #x1F6AF))
; 🚰	Potable Water Symbol
(char-name '|:potable_water:| (integer->char #x1F6B0))
; 🚱	Non-Potable Water Symbol
(char-name '|:non-potable_water:| (integer->char #x1F6B1))
; 🚲	Bicycle
(char-name '|:bike:| (integer->char #x1F6B2))
; 🚳	No Bicycles
(char-name '|:no_bicycles:| (integer->char #x1F6B3))
; 🚴	Bicyclist
(char-name '|:bicyclist:| (integer->char #x1F6B4))
; 🚵	Mountain Bicyclist
(char-name '|:mountain_bicyclist:| (integer->char #x1F6B5))
; 🚶	Pedestrian
(char-name '|:walking:| (integer->char #x1F6B6))
; 🚷	No Pedestrians
(char-name '|:no_pedestrians:| (integer->char #x1F6B7))
; 🚸	Children Crossing
(char-name '|:children_crossing:| (integer->char #x1F6B8))
; 🚹	Mens Symbol
(char-name '|:mens:| (integer->char #x1F6B9))
; 🚺	Womens Symbol
(char-name '|:womens:| (integer->char #x1F6BA))
; 🚻	Restroom
(char-name '|:restroom:| (integer->char #x1F6BB))
; 🚼	Baby Symbol
(char-name '|:baby_symbol:| (integer->char #x1F6BC))
; 🚽	Toilet
(char-name '|:toilet:| (integer->char #x1F6BD))
; 🚾	Water Closet
(char-name '|:wc:| (integer->char #x1F6BE))
; 🚿	Shower
(char-name '|:shower:| (integer->char #x1F6BF))
; 🛀	Bath
(char-name '|:bath:| (integer->char #x1F6C0))
; 🛁	Bathtub
(char-name '|:bathtub:| (integer->char #x1F6C1))
; 🛂	Passport Control
(char-name '|:passport_control:| (integer->char #x1F6C2))
; 🛃	Customs
(char-name '|:customs:| (integer->char #x1F6C3))
; 🛄	Baggage Claim
(char-name '|:baggage_claim:| (integer->char #x1F6C4))
; 🛅	Left Luggage
(char-name '|:left_luggage:| (integer->char #x1F6C5))

) ;unitex-named-chars
