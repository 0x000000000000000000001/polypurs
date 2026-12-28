# Python ML inference service covering pip pinning, cache dir, env inheritance
FROM python:3.12-slim AS pybase
WORKDIR /srv/ml

ENV PYTHONDONTWRITEBYTECODE=1 \
    PYTHONUNBUFFERED=1

RUN pip install numpy pandas scikit-learn
RUN pip install --no-cache-dir torch==2.3.0 torchvision==0.18.0
RUN pip install -r requirements.txt

FROM pybase AS pyworker
ENV PIP_NO_CACHE_DIR=1
RUN pip install fastapi==0.111.0 uvicorn==0.30.1
RUN pip install requests

COPY app.py /srv/ml/app.py
COPY models/ /srv/ml/models/

USER 1000
HEALTHCHECK --interval=20s --timeout=3s CMD ["python", "-c", "print(1)"]
HEALTHCHECK NONE
CMD ["uvicorn", "app:app", "--host", "0.0.0.0", "--port", "8000"]

FROM ubuntu AS untagged-final
WORKDIR /app
USER 1000
CMD ["/bin/true"]
