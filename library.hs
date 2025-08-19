import Data.Time.Clock
import Data.List
import Control.Exception
import Control.Concurrent (threadDelay)
import qualified Data.Functor

-- Definición del tipo de datos para representar la información de un libro prestado
data LibroPrestado = LibroPrestado {
    idLibro    :: String,
    nombreLibro :: String,
    autor      :: String,
    prestamo   :: UTCTime,
    devolucion :: Maybe UTCTime
} deriving (Show, Read)

-- Función para registrar el préstamo de un libro
registrarPrestamo :: String -> String -> String -> UTCTime -> [LibroPrestado] -> Either String [LibroPrestado]
registrarPrestamo codigo nombre autor tiempo biblioteca =
    case find (\l -> idLibro l == codigo && devolucion l == Nothing) biblioteca of
        Just _  -> Left "Ese libro ya está prestado y no se puede volver a prestar."
        Nothing -> Right (LibroPrestado codigo nombre autor tiempo Nothing : biblioteca)

-- Función para registrar la devolución de un libro
registrarDevolucion :: String -> UTCTime -> [LibroPrestado] -> (Bool, [LibroPrestado])
registrarDevolucion codigo tiempo biblioteca =
    let (encontrado, nuevaBib) = foldr
            (\l (ok, acc) ->
                if idLibro l == codigo && devolucion l == Nothing
                   then (True, l { devolucion = Just tiempo } : acc)
                   else (ok, l : acc))
            (False, []) biblioteca
    in (encontrado, nuevaBib)

-- Función para buscar un libro por su código en la biblioteca
buscarLibro :: String -> [LibroPrestado] -> Maybe LibroPrestado
buscarLibro codigo = find (\l -> codigo == idLibro l && isNothing (devolucion l))
    where
        isNothing Nothing = True
        isNothing _       = False

-- Función para calcular el tiempo que un libro estuvo prestado
tiempoEnBiblioteca :: LibroPrestado -> UTCTime -> NominalDiffTime
tiempoEnBiblioteca libro tiempoActual =
    case devolucion libro of
        Just tiempoDev -> diffUTCTime tiempoDev (prestamo libro)
        Nothing        -> diffUTCTime tiempoActual (prestamo libro)

-- Función para guardar la información de los libros en un archivo de texto
guardarBiblioteca :: [LibroPrestado] -> IO ()
guardarBiblioteca biblioteca = do
    resultado <- reintentar 5 (writeFile "library.txt" (unlines (map show biblioteca)))
    case resultado of
        Left ex -> putStrLn $ "Error guardando el libro: " ++ show ex
        Right _ -> putStrLn "Biblioteca actualizada en el archivo library.txt."

-- Función para reintentar una operación en caso de error
reintentar :: Int -> IO a -> IO (Either IOException a)
reintentar 0 accion = catch (accion Data.Functor.<&> Right) (\(ex :: IOException) -> return (Left ex))
reintentar n accion = do
    resultado <- catch (accion Data.Functor.<&> Right) (\(ex :: IOException) -> return (Left ex))
    case resultado of
        Left _ -> do
            threadDelay 1000000 
            reintentar (n - 1) accion
        Right val -> return (Right val)

-- Función para cargar la información de los libros desde un archivo de texto
cargarBiblioteca :: IO [LibroPrestado]
cargarBiblioteca = do
    resultado <- try (readFile "library.txt") :: IO (Either IOException String)
    case resultado of
        Left _ -> return []
        Right contenido -> length contenido `seq` return (map read (lines contenido))

-- Función para mostrar la información de un libro como cadena de texto
mostrarLibro :: LibroPrestado -> String
mostrarLibro libro =
    "ID: " ++ idLibro libro ++
    ", Título: " ++ nombreLibro libro ++
    ", Autor: " ++ autor libro ++
    ", Préstamo: " ++ show (prestamo libro) ++
    ", Devolución: " ++ show (devolucion libro)

-- Función principal del programa
main :: IO ()
main = do
    biblioteca <- cargarBiblioteca
    putStrLn "¡Bienvenido al Sistema de Préstamos de Libros!"
    cicloPrincipal biblioteca

-- Ciclo principal del programa
cicloPrincipal :: [LibroPrestado] -> IO ()
cicloPrincipal biblioteca = do
    putStrLn "\nSeleccione una opción:"
    putStrLn "1. Registrar préstamo de libro"
    putStrLn "2. Registrar devolución de libro"
    putStrLn "3. Buscar libro por ID"
    putStrLn "4. Listar los libros de la biblioteca"
    putStrLn "5. Salir"

    opcion <- getLine
    case opcion of
        "1" -> do
            putStrLn "Ingrese el ID del libro:"
            codigo <- getLine
            putStrLn "Ingrese el título del libro:"
            nombre <- getLine
            putStrLn "Ingrese el autor del libro:"
            autorLibro <- getLine
            tiempoActual <- getCurrentTime
            case registrarPrestamo codigo nombre autorLibro tiempoActual biblioteca of
                Left err -> putStrLn err >> cicloPrincipal biblioteca
                Right bibliotecaAct -> do
                    putStrLn $ "Libro '" ++ nombre ++ "' prestado con ID " ++ codigo ++ "."
                    guardarBiblioteca bibliotecaAct
                    cicloPrincipal bibliotecaAct

        "2" -> do
            putStrLn "Ingrese el ID del libro:"
            codigo <- getLine
            tiempoActual <- getCurrentTime
            let (existe, bibliotecaAct) = registrarDevolucion codigo tiempoActual biblioteca
            if existe
                then putStrLn $ "Libro con ID " ++ codigo ++ " devuelto correctamente."
                else putStrLn "No se encontró un préstamo activo con ese ID."
            guardarBiblioteca bibliotecaAct
            cicloPrincipal bibliotecaAct

        "3" -> do
            putStrLn "Ingrese el ID del libro:"
            codigo <- getLine
            tiempoActual <- getCurrentTime
            case buscarLibro codigo biblioteca of
                Just libro -> do
                    let tiempoTotal = tiempoEnBiblioteca libro tiempoActual
                    putStrLn $ "El libro con ID " ++ codigo ++ " está actualmente prestado."
                    putStrLn $ "Título: " ++ nombreLibro libro ++ ", Autor: " ++ autor libro
                    putStrLn $ "Tiempo prestado: " ++ show tiempoTotal ++ " segundos."
                Nothing -> putStrLn "Libro no encontrado o ya devuelto."
            cicloPrincipal biblioteca
            
        "4" -> do
            putStrLn "Mostrando lista de préstamos"
            bibliotecaAct <- cargarBiblioteca
            mapM_ (putStrLn . mostrarLibro) bibliotecaAct
            cicloPrincipal bibliotecaAct

        "5" -> putStrLn "¡Hasta luego!"
        _ -> do
            putStrLn "Opción no válida."
            cicloPrincipal biblioteca