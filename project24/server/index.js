require('dotenv').config();
const express = require("express");
const bodyParser = require('body-parser')
const postApiRouter = require("./postapi");

const app = express();
app.use(bodyParser.json());
app.use(bodyParser.urlencoded({ extended: true }));

const PORT = 3001;

app.get("/", (req, res) => {
    res.send("Hello World from Server!");
});

app.get("/api/users", (req, res) => {
    return res.json({
        users:
            [
                {
                    "id": 1,
                    "desc": "quia et suscipit\nsuscipit recusandae consequuntur expedita et cum\nreprehenderit molestiae ut ut quas totam\nnostrum rerum est autem sunt rem eveniet architecto"
                },
                {
                    "id": 2,
                    "desc": "est rerum tempore vitae\nsequi sint nihil reprehenderit dolor beatae ea dolores neque\nfugiat blanditiis voluptate porro vel nihil molestiae ut reiciendis\nqui aperiam non debitis possimus qui neque nisi nulla"
                }
            ]
    });
});

app.use("/api", postApiRouter);

app.listen(PORT, () => console.log(`Listening on port ${PORT}`));