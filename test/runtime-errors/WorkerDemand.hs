module WorkerDemand where

step n x = if n <= 0 then x else step (n-1) (x * 0)
main = print (step 10 (error "demanded accumulator"))
