package main

import (
	"context"
	"fmt"
	"log"
	"net/http"
	"os"

	"github.com/jackc/pgx/v5/pgxpool"
)

func main() {
	db, err := pgxpool.New(context.Background(), os.Getenv("DATABASE_URL"))
	if err != nil {
		log.Fatal(err)
	}
	http.HandleFunc("/login", func(w http.ResponseWriter, r *http.Request) {
		fmt.Fprint(w, "<title>Sign in</title><main><h1>Sign in</h1></main>")
	})
	http.HandleFunc("/", func(w http.ResponseWriter, r *http.Request) {
		var name string
		sid, _ := r.Cookie("sid")
		if sid == nil || db.QueryRow(r.Context(), "select name from sessions where id = $1", sid.Value).Scan(&name) != nil {
			http.Redirect(w, r, "/login", http.StatusFound)
			return
		}
		fmt.Fprintf(w, "<title>Canary</title><main style=\"width:600px\"><h1>Orders</h1><p>Signed in as %s</p></main>", name)
	})
	log.Fatal(http.ListenAndServe("127.0.0.1:"+os.Getenv("PORT"), nil))
}
