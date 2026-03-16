# Metodo de Biseccion

Polinomo = function(x){
  f= x-2^(-x)
  f
}

 Raiz_biseccion = function(a,b,tol,n){
   
   #Paso 1
   i=1
   FA = Polinomo(a)
   
   #Paso 2
   while(i<n){
     
     #Paso 3
     p= a + (b-a) / 2
     FP = Polinomo(p)
     print(c(i,p))
     
     #Paso 4
     if(FP ==0 | (b-a)/2 < tol){
       return(p)
     }
     
     #Paso 5
     i=i+1
     
     #Paso 6
     if(FP*FA>0){
       a=p
       FA=FP
     }
     else{
       b=p
     }
     
   } 
   #Paso 7
   return(paste("El metodo fallo luego de ", n ,"iteraciones."))
 }