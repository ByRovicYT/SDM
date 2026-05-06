{-# LANGUAGE DataKinds         #-}
{-# LANGUAGE TypeOperators     #-}
{-# LANGUAGE DeriveGeneric     #-}
{-# LANGUAGE OverloadedStrings #-}

module Main where

import           Data.Aeson          (FromJSON, ToJSON)
import           Data.Text           (Text)
import qualified Data.Text           as T
import           GHC.Generics        (Generic)
import           Network.Wai         (Application, Request)
import           Network.Wai.Handler.Warp (run)
import           Network.Wai.Middleware.Cors
import           Servant

-- ─────────────────────────────────────────────
-- 1.  Tipos de datos (JSON)
-- ─────────────────────────────────────────────

-- Petición: lista de síntomas enviada por el frontend
data ConsultaRequest = ConsultaRequest
    { sintomas :: [Text]
    } deriving (Generic, Show)

instance FromJSON ConsultaRequest
instance ToJSON   ConsultaRequest

-- Respuesta: diagnóstico + recomendación
data ConsultaResponse = ConsultaResponse
    { diagnostico    :: Text
    , recomendacion  :: Text
    } deriving (Generic, Show)

instance FromJSON ConsultaResponse
instance ToJSON   ConsultaResponse

-- ─────────────────────────────────────────────
-- 2.  Definición de la API con Servant
-- ─────────────────────────────────────────────

type MedicoAPI =
    "consulta" :> ReqBody '[JSON] ConsultaRequest
               :> Post    '[JSON] ConsultaResponse

-- ─────────────────────────────────────────────
-- 3.  Lógica de diagnóstico (guards + elem)
-- ─────────────────────────────────────────────

-- Alias para mejorar la legibilidad
tiene :: Text -> [Text] -> Bool
tiene s lista = s `elem` lista

-- Función principal de diagnóstico
diagnosticar :: [Text] -> ConsultaResponse

-- Regla 1 – Gripe: fiebre + tos
diagnosticar ss
    | tiene "fiebre" ss && tiene "tos" ss
    = ConsultaResponse
        "Gripe"
        "Reposo, líquidos abundantes y paracetamol. Consulte a su médico si los síntomas persisten más de 5 días."

-- Regla 2 – Migraña: dolor de cabeza + fiebre
diagnosticar ss
    | tiene "dolor de cabeza" ss && tiene "fiebre" ss
    = ConsultaResponse
        "Posible migraña con fiebre"
        "Tome analgésicos, descanse en un cuarto oscuro y silencioso. Evalúe visita médica urgente."

-- Regla 3 – Neumonía: dificultad para respirar
diagnosticar ss
    | tiene "dificultad para respirar" ss
    = ConsultaResponse
        "Posible neumonía o afección respiratoria grave"
        "Acuda a urgencias de inmediato. No retrase la atención médica."

-- Regla 4 – COVID-19: fiebre + tos + pérdida del olfato
diagnosticar ss
    | tiene "fiebre" ss && tiene "tos" ss && tiene "pérdida del olfato" ss
    = ConsultaResponse
        "Posible COVID-19"
        "Aíslese, realícese una prueba PCR y contacte a su médico de cabecera."

-- Regla 5 – Gastroenteritis: náuseas + vómito + diarrea
diagnosticar ss
    | tiene "náuseas" ss && tiene "vómito" ss && tiene "diarrea" ss
    = ConsultaResponse
        "Gastroenteritis aguda"
        "Dieta blanda, suero oral y reposo. Evite alimentos sólidos durante 24 horas."

-- Regla 6 – Deshidratación: mareo + sed + fatiga
diagnosticar ss
    | tiene "mareo" ss && tiene "sed excesiva" ss && tiene "fatiga" ss
    = ConsultaResponse
        "Posible deshidratación"
        "Ingiera líquidos de inmediato (agua, suero oral). Si pierde la consciencia, llame al 911."

-- Regla 7 – Infección urinaria: ardor al orinar + dolor abdominal
diagnosticar ss
    | tiene "ardor al orinar" ss && tiene "dolor abdominal" ss
    = ConsultaResponse
        "Posible infección urinaria (ITU)"
        "Consulte a su médico para antibioticoterapia. Beba agua en abundancia mientras tanto."

-- Regla 8 – Alergia: estornudos + ojos llorosos + picazón
diagnosticar ss
    | tiene "estornudos" ss && tiene "ojos llorosos" ss && tiene "picazón" ss
    = ConsultaResponse
        "Reacción alérgica"
        "Tome antihistamínicos de venta libre. Evite el alérgeno. Consulte al médico si hay dificultad para respirar."

-- Regla 9 – Hipertensión: dolor de cabeza + visión borrosa + zumbido
diagnosticar ss
    | tiene "dolor de cabeza" ss && tiene "visión borrosa" ss && tiene "zumbido en oídos" ss
    = ConsultaResponse
        "Posible crisis hipertensiva"
        "Mida su presión arterial de inmediato. Si supera 180/120 mmHg, acuda a urgencias."

-- Regla 10 – Diabetes (alarma): sed excesiva + visión borrosa + hormigueo
diagnosticar ss
    | tiene "sed excesiva" ss && tiene "visión borrosa" ss && tiene "hormigueo en pies" ss
    = ConsultaResponse
        "Posibles síntomas de diabetes descontrolada"
        "Consulte a un endocrinólogo. Mida su glucosa en sangre lo antes posible."

-- Regla 11 – Infarto: dolor en el pecho + dolor en brazo izquierdo
diagnosticar ss
    | tiene "dolor en el pecho" ss && tiene "dolor en brazo izquierdo" ss
    = ConsultaResponse
        "POSIBLE INFARTO AL MIOCARDIO — EMERGENCIA"
        "Llame al 911 AHORA. No conduzca. Mastique una aspirina (si no es alérgico) y permanezca en reposo."

-- Regla 12 – Resfriado común: tos + congestión nasal (sin fiebre)
diagnosticar ss
    | tiene "tos" ss && tiene "congestión nasal" ss
    = ConsultaResponse
        "Resfriado común"
        "Reposo, vitamina C, líquidos calientes y descongestionantes nasales. Sin antibióticos necesarios."

-- Regla por defecto – síntomas insuficientes o no reconocidos
diagnosticar ss
    | not (null ss)
    = ConsultaResponse
        "Síntomas no concluyentes"
        "Los síntomas seleccionados no permiten un diagnóstico preciso. Consulte a su médico para una evaluación completa."

diagnosticar _
    = ConsultaResponse
        "Sin síntomas seleccionados"
        "Por favor, seleccione al menos un síntoma para obtener un diagnóstico."

-- ─────────────────────────────────────────────
-- 4.  Manejador del endpoint
-- ─────────────────────────────────────────────

consultaHandler :: ConsultaRequest -> Handler ConsultaResponse
consultaHandler req = do
    let ss   = sintomas req
    let resp = diagnosticar ss
    return resp

-- ─────────────────────────────────────────────
-- 5.  Servidor + CORS + Warp
-- ─────────────────────────────────────────────

medicoServer :: Server MedicoAPI
medicoServer = consultaHandler

medicoApp :: Application
medicoApp = cors corsPolicy $ serve (Proxy :: Proxy MedicoAPI) medicoServer

corsPolicy :: Request -> Maybe CorsResourcePolicy
corsPolicy _ = Just CorsResourcePolicy
    { corsOrigins        = Nothing          -- Permite cualquier origen
    , corsMethods        = ["POST", "OPTIONS"]
    , corsRequestHeaders = ["Content-Type"]
    , corsExposedHeaders = Nothing
    , corsMaxAge         = Just 86400
    , corsVaryOrigin     = False
    , corsRequireOrigin  = False
    , corsIgnoreFailures = False
    }

main :: IO ()
main = do
    putStrLn "╔══════════════════════════════════════════╗"
    putStrLn "║   Sistema de Diagnóstico Médico          ║"
    putStrLn "║   Backend corriendo en puerto 8080       ║"
    putStrLn "║   POST http://localhost:8080/consulta    ║"
    putStrLn "╚══════════════════════════════════════════╝"
    run 8080 medicoApp