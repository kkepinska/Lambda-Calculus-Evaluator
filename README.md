Ten projekt implementuje evaluator oraz parser dla lambda termów. Udostępniac również możliwość śledzenia redukcji zachodzących w lambda termie krok po kroku. 
Możliwe są dwie strsategie ewaluacji: Normal Oreder oraz eager. 
Ponadto udostępnione są trzy różne tryby: 
- interactive (wyrażenia będą się pojawiać po każdym kroku redukcji (po kliknięciu enter) i będą pokazywać która część termu jest redukowana)
- step (również wyświatlane są kroki redukcji ale wszystkie na raz)
- result (prezentowany jest jedynie wynik redukcji)

Sposób użycia : (result|step|interactive):(NormalOrder|Eager):(term)
na przykład:
result:NormalOrder:((/x.x) dwd)
step:NormalOrder:(((/m.(/n.(/f.(/x.((m f) ((n f) x)))))) (/f.(/x.(f (f (f x)))))) (/f.(/x.(f (f x)))))
interactive:Eager:(((/m.(/n.(/f.(/x.((m f) ((n f) x)))))) (/f.(/x.(f (f (f x)))))) (/f.(/x.(f (f x)))))

Uzyty jest język ocaml oraz dune.
sposób użycia: 
dune build
dune exec bin/main.exe
dune runtest
