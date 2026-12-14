import React, { useEffect, useRef, useState } from 'react';
import { Container, Typography, Button, Paper, Box } from '@mui/material';

const CANVAS_WIDTH = 640;
const CANVAS_HEIGHT = 400;
const PADDLE_WIDTH = 12;
const LEFT_PADDLE_HEIGHT = 200;
const RIGHT_PADDLE_HEIGHT = 20;
const BALL_SIZE = 12;

function PlayGame() {
    const canvasRef = useRef(null);
    const [scores, setScores] = useState({ left: 0, right: 0 });
    const [gameKey, setGameKey] = useState(0);

    const stateRef = useRef({
        leftY: CANVAS_HEIGHT / 2 - LEFT_PADDLE_HEIGHT / 2,
        rightY: CANVAS_HEIGHT / 2 - RIGHT_PADDLE_HEIGHT / 2,
        ballX: CANVAS_WIDTH / 2 - BALL_SIZE / 2,
        ballY: CANVAS_HEIGHT / 2 - BALL_SIZE / 2,
        ballVX: 4.5,
        ballVY: 3,
        keys: { w: false, s: false },
    });

    const resetBall = (direction = 1) => {
        const s = stateRef.current;
        s.ballX = CANVAS_WIDTH / 2 - BALL_SIZE / 2;
        s.ballY = CANVAS_HEIGHT / 2 - BALL_SIZE / 2;
        s.ballVX = 4.5 * direction;
        s.ballVY = (Math.random() * 4 - 2) || 2.5;
    };

    const restartGame = () => {
        setScores({ left: 0, right: 0 });
        stateRef.current.leftY = CANVAS_HEIGHT / 2 - LEFT_PADDLE_HEIGHT / 2;
        stateRef.current.rightY = CANVAS_HEIGHT / 2 - RIGHT_PADDLE_HEIGHT / 2;
        resetBall(1);
        setGameKey((k) => k + 1);
    };

    useEffect(() => {
        const handleKeyDown = (e) => {
            const k = e.key.toLowerCase();
            if (k === 'w' || k === 's') {
                stateRef.current.keys[k] = true;
            }
        };

        const handleKeyUp = (e) => {
            const k = e.key.toLowerCase();
            if (k === 'w' || k === 's') {
                stateRef.current.keys[k] = false;
            }
        };

        window.addEventListener('keydown', handleKeyDown);
        window.addEventListener('keyup', handleKeyUp);

        let animationFrameId;

        const loop = () => {
            const canvas = canvasRef.current;
            if (!canvas) return;
            const ctx = canvas.getContext('2d');
            const s = stateRef.current;

            // Player paddle movement (W / S)
            const paddleSpeed = 6;
            if (s.keys.w) s.leftY -= paddleSpeed;
            if (s.keys.s) s.leftY += paddleSpeed;
            s.leftY = Math.max(0, Math.min(CANVAS_HEIGHT - LEFT_PADDLE_HEIGHT, s.leftY));

            // Simple right paddle tracking
            const rightCenter = s.rightY + RIGHT_PADDLE_HEIGHT / 2;
            const ballCenter = s.ballY + BALL_SIZE / 2;
            const aiSpeed = 3.6;
            if (rightCenter < ballCenter - 8) s.rightY += aiSpeed;
            else if (rightCenter > ballCenter + 8) s.rightY -= aiSpeed;
            s.rightY = Math.max(0, Math.min(CANVAS_HEIGHT - RIGHT_PADDLE_HEIGHT, s.rightY));

            // Ball movement
            s.ballX += s.ballVX;
            s.ballY += s.ballVY;

            // Top & bottom wall bounce
            if (s.ballY <= 0) {
                s.ballY = 0;
                s.ballVY = Math.abs(s.ballVY);
            } else if (s.ballY + BALL_SIZE >= CANVAS_HEIGHT) {
                s.ballY = CANVAS_HEIGHT - BALL_SIZE;
                s.ballVY = -Math.abs(s.ballVY);
            }

            // Left paddle collision
            const leftPaddleX = 24;
            if (
                s.ballVX < 0 &&
                s.ballX <= leftPaddleX + PADDLE_WIDTH &&
                s.ballX + BALL_SIZE >= leftPaddleX &&
                s.ballY + BALL_SIZE >= s.leftY &&
                s.ballY <= s.leftY + LEFT_PADDLE_HEIGHT
            ) {
                s.ballX = leftPaddleX + PADDLE_WIDTH;
                const hitOffset =
                    (s.ballY + BALL_SIZE / 2 - (s.leftY + LEFT_PADDLE_HEIGHT / 2)) /
                    (LEFT_PADDLE_HEIGHT / 2);
                const speed = Math.min(9.5, Math.hypot(s.ballVX, s.ballVY) * 1.05);
                s.ballVX = Math.abs(speed * Math.cos(hitOffset * 0.6));
                s.ballVY = speed * Math.sin(hitOffset * 0.6);
            }

            // Right paddle collision
            const rightPaddleX = CANVAS_WIDTH - 24 - PADDLE_WIDTH;
            if (
                s.ballVX > 0 &&
                s.ballX + BALL_SIZE >= rightPaddleX &&
                s.ballX <= rightPaddleX + PADDLE_WIDTH &&
                s.ballY + BALL_SIZE >= s.rightY &&
                s.ballY <= s.rightY + RIGHT_PADDLE_HEIGHT
            ) {
                s.ballX = rightPaddleX - BALL_SIZE;
                const hitOffset =
                    (s.ballY + BALL_SIZE / 2 - (s.rightY + RIGHT_PADDLE_HEIGHT / 2)) /
                    (RIGHT_PADDLE_HEIGHT / 2);
                const speed = Math.min(9.5, Math.hypot(s.ballVX, s.ballVY) * 1.05);
                s.ballVX = -Math.abs(speed * Math.cos(hitOffset * 0.6));
                s.ballVY = speed * Math.sin(hitOffset * 0.6);
            }

            // Score check
            if (s.ballX + BALL_SIZE < 0) {
                setScores((prev) => ({ ...prev, right: prev.right + 1 }));
                resetBall(1);
            } else if (s.ballX > CANVAS_WIDTH) {
                setScores((prev) => ({ ...prev, left: prev.left + 1 }));
                resetBall(-1);
            }

            // Render frame
            ctx.fillStyle = '#111827';
            ctx.fillRect(0, 0, CANVAS_WIDTH, CANVAS_HEIGHT);

            // Center dashed line
            ctx.strokeStyle = '#374151';
            ctx.setLineDash([8, 8]);
            ctx.beginPath();
            ctx.moveTo(CANVAS_WIDTH / 2, 0);
            ctx.lineTo(CANVAS_WIDTH / 2, CANVAS_HEIGHT);
            ctx.stroke();
            ctx.setLineDash([]);

            // Paddles & ball
            ctx.fillStyle = '#f9fafb';
            ctx.fillRect(leftPaddleX, s.leftY, PADDLE_WIDTH, LEFT_PADDLE_HEIGHT);
            ctx.fillRect(rightPaddleX, s.rightY, PADDLE_WIDTH, RIGHT_PADDLE_HEIGHT);
            ctx.fillRect(s.ballX, s.ballY, BALL_SIZE, BALL_SIZE);

            animationFrameId = requestAnimationFrame(loop);
        };

        animationFrameId = requestAnimationFrame(loop);

        return () => {
            cancelAnimationFrame(animationFrameId);
            window.removeEventListener('keydown', handleKeyDown);
            window.removeEventListener('keyup', handleKeyUp);
        };
    }, [gameKey]);

    const handleMouseMove = (e) => {
        const canvas = canvasRef.current;
        if (!canvas) return;
        const rect = canvas.getBoundingClientRect();
        const scaleY = CANVAS_HEIGHT / rect.height;
        const relativeY = (e.clientY - rect.top) * scaleY;
        stateRef.current.leftY = Math.max(
            0,
            Math.min(CANVAS_HEIGHT - LEFT_PADDLE_HEIGHT, relativeY - LEFT_PADDLE_HEIGHT / 2)
        );
    };

    return (
        <Container maxWidth="md">
            <Paper elevation={3} sx={{ p: 3, textAlign: 'center' }}>
                <Typography variant="h4" gutterBottom>
                    Pong
                </Typography>
                <Typography variant="h6" sx={{ mb: 2 }}>
                    You: {scores.left} — Opponent: {scores.right}
                </Typography>
                <Box sx={{ display: 'flex', justifyContent: 'center', mb: 2 }}>
                    <canvas
                        ref={canvasRef}
                        width={CANVAS_WIDTH}
                        height={CANVAS_HEIGHT}
                        onMouseMove={handleMouseMove}
                        style={{
                            width: '100%',
                            maxWidth: `${CANVAS_WIDTH}px`,
                            height: 'auto',
                            borderRadius: '8px',
                            cursor: 'none',
                        }}
                    />
                </Box>
                <Typography variant="body2" color="text.secondary" sx={{ mb: 2 }}>
                    Move with W / S keys or move your mouse over the arena.
                </Typography>
                <Button variant="contained" onClick={restartGame}>
                    Restart Game
                </Button>
            </Paper>
        </Container>
    );
}

export default PlayGame;