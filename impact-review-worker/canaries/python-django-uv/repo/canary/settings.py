import os
from urllib.parse import urlparse

db = urlparse(os.environ["DATABASE_URL"])
SECRET_KEY = "canary"
ALLOWED_HOSTS = ["*"]
ROOT_URLCONF = "canary.urls"
INSTALLED_APPS = ["canary"]
DATABASES = {"default": {"ENGINE": "django.db.backends.postgresql", "NAME": db.path[1:], "USER": db.username, "HOST": db.hostname, "PORT": db.port}}
USE_TZ = True
