from django.http import HttpResponse
from django.shortcuts import redirect
from django.urls import path

from canary.models import Session


def home(request):
    session = Session.objects.filter(id=request.COOKIES.get("sid", "")).first()
    if not session:
        return redirect("/login")
    return HttpResponse(f'<title>Canary</title><main style="width:600px"><h1>Orders</h1><p>Signed in as {session.name}</p></main>')


urlpatterns = [
    path("", home),
    path("login", lambda request: HttpResponse("<title>Sign in</title><main><h1>Sign in</h1></main>")),
]
