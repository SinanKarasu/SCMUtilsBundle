                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;;; SI units

(define SI
  (define-unit-system 'SI
  (list '&meter "m" "length")
  (list '&kilogram "kg" "mass")
  (list '&second "s" "time")
  (list '&ampere "A" "electric current")
  (list '&kelvin "K" "temperature")
  (list '&mole "mol" "amount of substance")
  (list '&candela "cd" "luminous intensity")
    
                                     
                                       
    
  ))

(define &angular &unitless)

(define-derived-unit SI '&radian 
  "rad" "plane angle" &angular)

(define-derived-unit SI '&steradian 
  "rad" "solid angle" &angular)


;;; Derived SI units

(define-derived-unit SI '&newton
  "N" "force" (g:/ (g:* &kilogram &meter) (g:square &second)))

(define-derived-unit SI '&joule
  "J" "energy" (g:* &newton &meter))


(define-derived-unit SI '&coulomb
  "C" "electric charge" (g:* &ampere &second))


(define-derived-unit SI '&watt
  "W" "power" (g:/ &joule &second))

(define-derived-unit SI '&volt
  "V" "electric potential" (g:/ &watt &ampere))

(define-derived-unit SI '&ohm
  "Ω" "electric resistance" (g:/ &volt &ampere))

(define-derived-unit SI '&siemens
  "S" "electric conductance" (g:/ &unitless &ohm))

(define-derived-unit SI '&farad
  "F" "capacitance" (g:/ &coulomb &volt))


(define-derived-unit SI '&weber
  "Wb" "magnetic flux" (g:* &volt &second))

(define-derived-unit SI '&henry
  "H" "inductance" (g:/ &weber &ampere))

(define-derived-unit SI '&hertz
  "Hz" "frequency" (g:/ &unitless &second))

(define-derived-unit SI '&tesla
  "T" "magnetic flux density" (g:/ &weber (g:square &meter)))

(define-derived-unit SI '&pascal
  "Pa" "pressure" (g:/ &newton (g:square &meter)))

;;;; SI multipliers

(define-multiplier '&exa "E" 18)

(define-multiplier '&peta "P" 15)

(define-multiplier '&tera "T" 12)

(define-multiplier '&giga "G" 9)

(define-multiplier '&mega "M" 6)

(define-multiplier '&kilo "k" 3)

(define-multiplier '&hecto "h" 2)

(define-multiplier '&deka "da" 1)

(define-multiplier '&deci "d" -1)

(define-multiplier '&centi "c" -2)

(define-multiplier '&milli "m" -3)

(define-multiplier '&micro "μ" -6)

(define-multiplier '&nano "n" -9)

(define-multiplier '&pico "p" -12)

(define-multiplier '&femto "f" -15)

(define-multiplier '&atto "a" -18)

;;; abbreviations

(define-multiplier '&E "E" 18)

(define-multiplier '&P "P" 15)

(define-multiplier '&T "T" 12)

(define-multiplier '&G "G" 9)

(define-multiplier '&M "M" 6)

(define-multiplier '&k "k" 3)

(define-multiplier '&h "h" 2)

(define-multiplier '&da "da" 1)

(define-multiplier '&d "d" -1)

(define-multiplier '&c "c" -2)

(define-multiplier '&m "m" -3)

(define-multiplier '&u "μ" -6)

(define-multiplier '&n "n" -9)

(define-multiplier '&p "p" -12)

(define-multiplier '&f "f" -15)

(define-multiplier '&a "a" -18)

;;; Other units in terms of SI system

(define-additional-unit SI '&lumen
  "lm" "luminous flux" (g:* &candela &steradian))

(define-additional-unit SI '&lux
  "lx" "illuminance" (g:/ &lumen (g:square &meter)))

(define-additional-unit SI '&katal
  "kat" "catalytic activity" (g:/ &mole &second))

(define-additional-unit SI '&becquerel
  "Bq" "activity" (g:/ &unitless &second))

(define-additional-unit SI '&gray
  "Gy" "absorbed dose" (g:/ &joule &kilogram))

(define-additional-unit SI '&sievert
  "Sv" "dose equivalent" (g:/ &joule &kilogram))


(define-additional-unit SI '&degree
  "°" "1/360 circle" &angular (g:/ :2pi 360))

(define-additional-unit SI '&gram
  "gm" "CGS mass" &kilogram 1/1000)

(define-additional-unit SI '&inch
  "in" "English length" &meter (g:* 2.54 &centi))

(define-additional-unit SI '&centimeter
  "cm" "CGS length" &meter 1/100)

(define-additional-unit SI '&pound
  "lb" "English force" &newton 4.4482)

(define-additional-unit SI '&slug
  "slug" "English mass" &kilogram 14.594)


(define-additional-unit SI '&foot
  "ft" "English length" &inch 12)

(define-additional-unit SI '&mile
  "mi" "English length" &foot 5280)


(define-additional-unit SI '&dyne
  "dyne" "Force" &newton 1.0e-5)

(define-additional-unit SI '&calorie	;at 20 C
  "cal" "Heat energy" &joule 4.1819)

(define-additional-unit SI '&minute
  "day" "Time" &second 60)

(define-additional-unit SI '&hour
  "day" "Time" &second 3600)

(define-additional-unit SI '&day
  "day" "Time" &second 86400)

(define-additional-unit SI '&year
  "yr" "Tropical year 1900"  &second 31556925.9747)

(define-additional-unit SI '&sidereal-year
  "syr" "Sidereal year 1900"  &second 3.1558149984e7)


(define-additional-unit SI '&AU
  "AU" "Astronomical Unit" &meter 149597870700)

(define-additional-unit SI '&arcsec
  "arcsec" "arc second" &radian (g:/ (g:* 2 :pi) (g:* 60 60 360)))


(define parsec
  (g:/ (& 1 &AU) (g:tan (& 1 &arcsec))))

(define-additional-unit SI '&pc
  "pc" "Parsec" &meter (u:value parsec))


(define speed-of-light (& 299792458 (g:/ &meter &second)))

(define-additional-unit SI '&ly
  "ly" "Light Year"
  &meter
  (u:value (g:* speed-of-light &year)))

(define-additional-unit SI '&esu
  "esu" "Electrostatic Unit"
  &coulomb
  (u:value (g:/ 1 (g:* 10 speed-of-light))))

(define-additional-unit SI '&ev
  "ev" "Electron Volt"
  &joule 1.602e-19)
