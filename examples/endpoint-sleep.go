import (
	"net/http"
	"time"
	"github.com/starfederation/datastar-go/datastar"
)

func main() {
	mux := http.NewServeMux()

	mux.HandleFunc("GET /endpoint", func(w http.ResponseWriter, r *http.Request) {
		sse := datastar.NewSSE(w, r)
		sse.PatchElements(`<div id="hal">Just a moment...</div>`)
		time.Sleep(1 * time.Second)
		sse.PatchElements(`<div id="hal">I’m sorry, Dave. I’m afraid I can’t do that.</div>`)
	})

	http.ListenAndServe(":3000", mux)
}
