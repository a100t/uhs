module StrictData where
data Holder a = Holder Int !a
main = print (seq (Holder undefined (error "strict field")) 3)
