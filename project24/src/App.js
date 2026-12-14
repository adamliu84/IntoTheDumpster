import React from 'react';
import { BrowserRouter as Router, Routes, Route } from 'react-router-dom';
import './App.css';
import Navbar from './components/NavBar';
import Home from './pages/Home';
import About from './pages/About';
import PlayGame from './pages/PlayGame';

function App() {
    return (
        <Router>
            <div className="App">
                <Navbar />
                <Routes>
                    <Route path="/" element={<Home />} />
                    <Route path="/about" element={<About />} />
                    <Route path="/play-game" element={<PlayGame />} />
                </Routes>
            </div>
        </Router>
    );
}

export default App;
