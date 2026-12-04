use axum::{extract::State, response::{Html, IntoResponse, Redirect, Response}, routing::get, Router};
use axum_extra::extract::CookieJar;
use std::sync::Arc;

async fn home(State(db): State<Arc<tokio_postgres::Client>>, jar: CookieJar) -> Response {
    let sid = jar.get("sid").map(|c| c.value().to_owned()).unwrap_or_default();
    match db.query_opt("select name from sessions where id = $1", &[&sid]).await {
        Ok(Some(row)) => Html(format!("<title>Canary</title><main style=\"width:600px\"><h1>Orders</h1><p>Signed in as {}</p></main>", row.get::<_, String>(0))).into_response(),
        _ => Redirect::to("/login").into_response(),
    }
}

#[tokio::main]
async fn main() {
    let (db, connection) = tokio_postgres::connect(&std::env::var("DATABASE_URL").unwrap(), tokio_postgres::NoTls).await.unwrap();
    tokio::spawn(connection);
    let app = Router::new()
        .route("/", get(home))
        .route("/login", get(|| async { Html("<title>Sign in</title><main><h1>Sign in</h1></main>") }))
        .with_state(Arc::new(db));
    let listener = tokio::net::TcpListener::bind(format!("127.0.0.1:{}", std::env::var("PORT").unwrap())).await.unwrap();
    axum::serve(listener, app).await.unwrap();
}
