from django.db import migrations, models


class Migration(migrations.Migration):
    initial = True
    operations = [
        migrations.CreateModel("Session", [("id", models.TextField(primary_key=True)), ("name", models.TextField())], options={"db_table": "sessions"}),
    ]
