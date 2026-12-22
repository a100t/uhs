module UnhandledIO where
main = ioError (userError "unhandled")
