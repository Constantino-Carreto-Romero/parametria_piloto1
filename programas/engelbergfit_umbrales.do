*===============================================================================
* engelbergfit_umbrales_corregido.do
* Copia de engelbergfit_umbrales.do (Artículo ENECI 2025 v2, do-files\engelbergfit,
* 11/06/2025) con TRES correcciones, marcadas con «CORRECCIÓN» en el código:
*   1. Dos tramos con puntos abajo y en medio (sin puntos arriba): el soporte
*      inferior usa t1 (probabilidad de abajo) y no t2 (probabilidad de arriba,
*      que en ese caso vale 0).
*   2. Varianza de la beta: el denominador es (a+b)^2*(a+b+1); el original
*      sumaba los dos factores en vez de multiplicarlos.
*   3. Si el ajuste de la beta no converge para una persona, ya no se detiene
*      el programa: esa persona queda sin resultado y <name>_noconv = 1.
* Todo lo demás es idéntico al original.
*===============================================================================



program engelbergfit

syntax varlist(min=2 max=2 numeric) [if] , PROBabilities(string asis) NAME(string asis) [TOTal(integer 100)] ID(string asis) [WIdth(integer 2)]

qui{ 
*Ejecución silenciosa del comando

marksample touse
*Crea variable "touse" que es igual a 1 si cumple con el condicional usado en el comando

token `varlist' 
*Separa losa argumentos de "varlist" en variables locales numeradas, "1" y "2"

local low `1'
local high `2'
*Definimos nuevos nombres para estas variables: "low" indica el porcentaje más bajo del rango y "high" el porcentaje más alto.

token `probabilities'
*Separa los argumentos de "probabilities" en tres variables locales numeradas, "1", "2" y "3"


local less `1'
local between `2'
local more `3'
*Definimos nuevos nombres para estas variables: "less" infica los puntos asignados a que el valor se encuentre por debajo del rango, "between" los puntos asignados a que esté dentro del rango, y "more" por encima del rango

tempvar totalcheck
gen `totalcheck'= `less' + `between' + `more'
*Creamos una variable local que sea igual al total de los puntos asignados

tempvar sumtotal
gen `sumtotal'= (`totalcheck'==`total')
*Creamos una variable local que verifica que el total de los puntos asignados sea igual al total que definimos (de manera predeterminada, es 100)

tempvar disc
gen `disc'=(`between'==0 & `less'!=0 & `more'!=0)
*Creamos una variable local que verifica que la distribución elegida no sea discontinua (que no tenga 0 en medio y peso positivo en ambos extremos)


tempvar less_nn between_nn more_nn
gen `less_nn'=(`less'>=0 & `less'!=.)
gen `between_nn'=(`between'>=0 & `between'!=.)
gen `more_nn'=(`more'>=0 & `more'!=.)
*Creamos tres variables locales que verifican que no hayan puntos negativos en la distribución

tempvar nonnegative

gen `nonnegative'=(`less_nn'==1 & `between_nn'==1 & `more_nn'==1)
*Creamos una variable local que es igual a 1 cuando no hay puntos negativos en ningún punto de la distribución

tempvar valid
gen `valid'=(`touse'==1 & `sumtotal'==1 & `disc'==0 & `nonnegative'==1)
*Creamos una variable que verifica que la observación sea válida, es decir, que cumpla los siguientes requisitos:
*1. Que sea parte del subconjunto seleccionado en el comando
*2. Que los puntos sumen al total definido por el comando (100 de manera predefinida)
*3. Que no sea discontinua
*4. Que no contenga probabilidades negativas



tempvar less_use between_use more_use

gen `less_use'=(`less'>0 & `less'!=.)
gen `between_use'=(`between'>0 & `between'!=.)
gen `more_use'=(`more'>0 & `more'!=.)
*Creamos tres variables locales que verifican si se dio una cantidad positiva de puntos a cada uno de las opciones posibles (por debajo, dentro y por encima del rango)

tempvar bin_use
gen `bin_use'=`less_use' +  `between_use' + `more_use'
*Creamos una variable local que indica cuántas opciones se usaron (1 a 3)


tempvar p_less p_between p_more


gen `p_less'=`less'/`total'
gen `p_between'=`between'/`total'
gen `p_more'=`more'/`total'
*Creamos tres variables locales que convierten los puntos asignados en probabilidades, dividiendo entre el total de puntos especificado por el comando (100 de manera predefinida).


******AJUSTE TRIANGULAR******

*Nota: Algunos de estos pasos se calculan para todas las variables, pero al final sólo se aplican para las personas que dieron 0 puntos a una o dos de las tres opciones.

tempvar alpha
gen `alpha'=max(`p_less', `p_between', `p_more')
*Se crea la variable local "alpha" que es igual a la probabildad más alta de las tres opciones 

tempvar mainbin
gen `mainbin'=1 if `alpha'==`p_less'
replace `mainbin'=2 if `alpha'==`p_between'
replace `mainbin'=3 if `alpha'==`p_more'
*Se crea una variable local que determina cuál es la opción con más peso determinando si su probabilidad es igual a "alpha"
*En caso de que hayan dos opciones con el mismo peso, es decir, 0.5 en una opción y 0.5 en otra, se elige la opción más alta. Esto resulta indiferente para el cálculo posterior.
******(Si la distribución fuera, por ejemplo, [40, 20, 40], tampoco importa cuál se elija porque al final no se hará el cálculo de la triangular para opciones sin ceros en la distribución).

tempvar p_less2 p_between2 p_more2 alpha2

gen `p_less2'=`p_less' if `p_less'!=`alpha'
replace `p_less2'=0 if `p_less'==`alpha'

gen `p_between2'=`p_between' if `p_between'!=`alpha'
replace `p_between2'=0 if `p_between'==`alpha'

gen `p_more2'=`p_more' if `p_more'!=`alpha'
replace `p_more2'=0 if `p_more'==`alpha'
*Se crean tres variables con el valor de probabildad asignada a cada opción, pero es 0 si es la opción más alta. Esto es un paso intermerdio para realizar el cálculo a continuación.

gen `alpha2'=max(`p_less2', `p_between2', `p_more2')
*Se crean una variable local que indica el valor de probabilidad de la segunda opción más probable. Esto sólo es relevante para distribuciones con exactamente un cero.

tempvar secondbin
gen `secondbin'=1 if `alpha2'==`p_less'
replace `secondbin'=2 if `alpha2'==`p_between'
replace `secondbin'=3 if `alpha2'==`p_more'
*Se crea una variable local que determina cuál es la opción con más peso determinando si su probabilidad es igual a "alpha2", que es el valor de probabilidad de la segunda opción más probable.




tempvar rango			
bysort `id': gen rango= `high' - `low'		
*Se crea una variable local que determina el tamaño del rango especificado por el individuo

	gen `name'_a=.
		gen `name'_b=.
			gen `name'_c=.
			
	
tempvar lowest highest			

gen `lowest'=`low'-`width'*(rango)
gen `highest'=`high'+`width'*(rango)

			
		
	
replace `name'_a = `low' if `mainbin'==2 & `bin_use'==1 & `valid'==1
replace `name'_b = `high' if `mainbin'==2 & `bin_use'==1 & `valid'==1


replace `name'_a = `lowest' if `mainbin'==1 & `bin_use'==1 & `valid'==1
replace `name'_b = `low' if `mainbin'==1 & `bin_use'==1 & `valid'==1


replace `name'_a = `high' if `mainbin'==3 & `bin_use'==1 & `valid'==1
replace `name'_b = `highest' if `mainbin'==3 & `bin_use'==1 & `valid'==1

replace `name'_c = (`name'_a + `name'_b)/2 if `bin_use'==1 & `valid'==1

*Cuando se usa sólo una opción, se establece el soporte de la distribución triangular igual a la opción utilizada. 




			
tempvar t1 t2
gen `t1'=(sqrt(`p_less'/2))/(1-sqrt((`p_less'/2)))
gen `t2'=(sqrt(`p_more'/2))/(1-sqrt((`p_more'/2)))


*Se crea una variable local "t", que determina la proporción del rango exterior que se usará para el soporte de la distribución triangular. (Engelberg 2009)
*NOTA: Cuando p=0.5, t=1, por lo que se usan completamente ambos rangos.





*Valores por encima del rango

replace `name'_a=`low' if `p_less'==0 & `bin_use'==2 & `valid'==1
replace `name'_b=`high'+`t2'*rango if `p_less'==0  & `bin_use'==2 & `valid'==1


*Valores por debajo del rango

* CORRECCIÓN 1: t1 (probabilidad de abajo); el original usaba t2, que aquí vale 0
replace `name'_a=`low'-`t1'*rango if `p_more'==0  & `bin_use'==2 & `valid'==1
replace `name'_b=`high' if `p_more'==0  & `bin_use'==2 & `valid'==1


replace `name'_c=(`name'_a + `name'_b)/2 if `bin_use'==2 & `valid'==1




/*
***Opción principal en extremos

tempvar density_less density_between density_more

gen `density_less'=`p_less'/(`width'*rango)
gen `density_between'=`p_between'/(rango)
gen `density_more'=`p_more'/(`width'*rango)




*Densidad debajo del rango es menor: se ajusta rango menor
*Densidad de rango intermedio es menor: se ajusta rango interno}
*Cuando el que tiene más probabilidad es menos denso, se usa la versión ajustada



*Más prob en izq.,
*Si densidad es menor, se ajusta el izquierdo usando el rango del central
*El menos denso tiene más prob:  t2

replace `name'_a=`low'-`t2'*rango  if `mainbin'==1 & `secondbin'==2 & `bin_use'==2 & `density_less'<`density_between' & `valid'==1
replace `name'_b=`high' if `mainbin'==1 & `secondbin'==2 & `bin_use'==2 & `density_less'<`density_between' & `valid'==1
replace `name'_c=`low'  if `mainbin'==1 & `secondbin'==2 & `bin_use'==2 & `density_less'<`density_between' & `valid'==1

*Más prob en izq.,
*Si densidad es mayor se ajusta el derecho, normal usando el rango del izquierdo
*El más denso tiene más prob:  t


replace `name'_a=`lowest' if `mainbin'==1 & `secondbin'==2 & `bin_use'==2 & `density_less'<`density_between' & `valid'==1
replace `name'_b=`low'+t*`width'*rango if `mainbin'==1 & `secondbin'==2 & `bin_use'==2 & `density_less'<`density_between' & `valid'==1
replace `name'_c=`low'  if `mainbin'==1 & `secondbin'==2 & `bin_use'==2 & `density_less'<`density_between' & `valid'==1


*Más prob en derecha.,
*Si densidad es menor, se ajusta el derecho usando el rango del central
*El menos denso tiene más prob:  t2

replace `name'_a=`low'  if `mainbin'==3 & `secondbin'==2 & `bin_use'==2 & `density_between'>=`density_more' & `valid'==1
replace `name'_b=`high'+`t2'*rango if `mainbin'==3 & `secondbin'==2 & `bin_use'==2 & `density_between'>`density_more' & `valid'==1
replace `name'_c=`high'  if `mainbin'==1 & `secondbin'==2 & `bin_use'==2 & `density_less'<`density_between' & `valid'==1


*Más prob en derecha.,
*Si densidad es mayor se ajusta el izquierdo, normal usando el rango del derecho
*El más denso tiene más prob:  t


replace `name'_a=`low'+t*`width'*rango if `mainbin'==3 & `secondbin'==2 & `bin_use'==2 & `density_between'<=`density_more' & `valid'==1
replace `name'_b=`highest' if `mainbin'==3 & `secondbin'==2 & `bin_use'==2 & `density_between'<`density_more' & `valid'==1
replace `name'_c=`high'  if `mainbin'==1 & `secondbin'==2 & `bin_use'==2 & `density_less'<`density_between' & `valid'==1
*/
	


preserve 

keep if `valid'==1 & `bin_use'==3
keep `varlist' `p_less' `p_between' `p_more' `id' rango

rename `p_less' p_1
rename `p_between' p_2
rename `p_more' p_3

reshape long p_, i(`id') j(bin)


	gen `name'_abeta=.
			gen `name'_bbeta=.

levelsof `id', local(ids)

bysort `id' (bin): gen F=sum(p_)

gen l=`low' - `width'*rango
gen r=`high' + `width'*rango

gen ceiling=`low' if bin==1
replace ceiling=`high' if bin==2
replace ceiling=r if bin==3

gen ceiling_01=(ceiling-l)/(r-l)

* CORRECCIÓN 3: si no converge, la persona queda sin resultado y se marca
gen `name'_noconv=0
foreach x in `ids'{
	capture nl (F=ibeta({a},{b},ceiling_01)) if `id'==`x', init(a 1.2 b 1.2 ) nocons 
	if _rc==0 {
	replace `name'_abeta=_b[/a] if `id'==`x'
	replace `name'_bbeta=_b[/b] if `id'==`x'
	}
	else replace `name'_noconv=1 if `id'==`x'
}

gen `name'_mean=(`name'_abeta/(`name'_abeta+`name'_bbeta))*(r-l)+l
gen `name'_median=invibeta(`name'_abeta,`name'_bbeta,0.5)*(r-l)+l
gen `name'_mode=(`name'_abeta-1)/(`name'_abeta+`name'_bbeta-2)*(r-l)+l


* CORRECCIÓN 2: (a+b)^2 * (a+b+1); el original sumaba en vez de multiplicar
gen `name'_var= ((r-l)^2)*(`name'_abeta*`name'_bbeta)/(((`name'_abeta+`name'_bbeta)^2)*(`name'_abeta+`name'_bbeta+1))

keep if bin==1

keep `id' `name'_abeta `name'_bbeta `name'_mean `name'_median `name'_mode `name'_var `name'_noconv

tempfile beta
save `beta'

restore 

merge 1:1 `id' using `beta', nogen

replace `name'_mean = (`name'_a + `name'_b +  `name'_c )/3 if `name'_a!=. & `valid'==1
replace `name'_median=`name'_a+sqrt(((`name'_b-`name'_a)*(`name'_c-`name'_a))/2) if `name'_c>=(`name'_a+`name'_b)/2 & `name'_a!=. & `valid'==1
replace `name'_median=`name'_b-sqrt(((`name'_b-`name'_a)*(`name'_b-`name'_c))/2) if `name'_c<=(`name'_a+`name'_b)/2 & `name'_a!=. & `valid'==1
replace `name'_mode=`name'_c if `name'_a!=. & `valid'==1


replace `name'_var= (`name'_a^2 + `name'_b^2 + `name'_c^2 - `name'_a*`name'_b - `name'_a*`name'_c - `name'_b*`name'_c)/18  if `name'_a!=. & `valid'==1


}

end 