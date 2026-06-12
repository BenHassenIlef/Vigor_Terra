from typing import Literal

from fastapi import APIRouter
from pydantic import BaseModel, Field

router = APIRouter()

ModelName = Literal["random_forest", "gradient_boosting", "stacking"]
QualityLabel = Literal["low", "moderate", "good", "excellent"]


class PredictionInput(BaseModel):
    pluviometrie: float = Field(..., ge=0, description="Pluviométrie (mm)")
    temperature: float = Field(..., description="Température moyenne (°C)")
    humidite: float = Field(..., ge=0, le=100, description="Humidité (%)")
    ph: float = Field(..., ge=0, le=14, description="pH du sol")
    azote: float = Field(..., ge=0, description="Azote N (%)")
    phosphore: float = Field(..., ge=0, description="Phosphore P (mg/kg)")
    potassium: float = Field(..., ge=0, description="Potassium K (mg/kg)")
    surface: float = Field(..., ge=0, description="Surface cultivée (ha)")


class PredictionRequest(BaseModel):
    model: ModelName = Field(default="gradient_boosting")
    features: PredictionInput


class PredictionResponse(BaseModel):
    rendement_t_ha: float
    unit: str = "t/ha"
    model: ModelName = "gradient_boosting"
    rendement_quality: QualityLabel
    anomaly_detected: bool
    anomaly_reason: str | None = None


def _compute_rf(f: PredictionInput) -> float:
    base = 2.5
    pluie_effect = min(f.pluviometrie / 400, 1.5) * 0.8
    temp_effect = 0.3 if 15 <= f.temperature <= 25 else 0.1
    ph_effect = 0.4 if 6 <= f.ph <= 8 else 0.1
    nutriments = (f.azote * 10 + f.phosphore / 50 + f.potassium / 200) * 0.1
    return round(base + pluie_effect + temp_effect + ph_effect + nutriments + 0.08, 2)


def _compute_gb(f: PredictionInput) -> float:
    rf = _compute_rf(f)
    return round(rf + 0.18 + (f.phosphore * 0.0012) + (f.temperature - 22) * 0.01, 2)


def _compute_stacking(f: PredictionInput) -> float:
    return round(0.3 * _compute_rf(f) + 0.7 * _compute_gb(f), 2)


def _evaluate_quality(rendement: float) -> QualityLabel:
    if rendement < 2.5:
        return "low"
    if rendement < 4.0:
        return "moderate"
    if rendement < 6.0:
        return "good"
    return "excellent"


def _detect_anomaly(f: PredictionInput, rendement: float) -> tuple[bool, str | None]:
    issues = []
    if not (5.5 <= f.ph <= 8.5):
        issues.append("pH hors de la plage agronomique")
    if not (5 <= f.temperature <= 40):
        issues.append("température hors de la plage normale")
    if not (20 <= f.humidite <= 95):
        issues.append("humidité hors de la plage normale")
    if not (80 <= f.pluviometrie <= 1200):
        issues.append("pluviométrie hors de la plage normale")
    if not (0.5 <= rendement <= 15):
        issues.append("rendement prédit anormal")
    return (bool(issues), " ; ".join(issues) if issues else None)


@router.post("/predict", response_model=PredictionResponse)
def predict_rendement(data: PredictionRequest | PredictionInput):
    if isinstance(data, PredictionInput):
        model_name: ModelName = "gradient_boosting"
        features = data
    else:
        model_name = data.model
        features = data.features

    if model_name == "random_forest":
        rendement = _compute_rf(features)
    elif model_name == "gradient_boosting":
        rendement = _compute_gb(features)
    else:
        rendement = _compute_stacking(features)

    anomaly_detected, anomaly_reason = _detect_anomaly(features, rendement)

    return PredictionResponse(
        rendement_t_ha=rendement,
        unit="t/ha",
        model=model_name,
        rendement_quality=_evaluate_quality(rendement),
        anomaly_detected=anomaly_detected,
        anomaly_reason=anomaly_reason,
    )
