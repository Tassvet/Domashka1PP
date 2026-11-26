package PPdoma7;

import java.util.ArrayDeque;
import java.util.Queue;
import java.util.concurrent.locks.LockSupport;

public class Semaphore {
    private int permits;
    private final Queue<Thread> waiting = new ArrayDeque<>();

    public Semaphore(int permits) {
        if (permits < 0) {
            throw new IllegalArgumentException("Количество разрешений не может быть отрицательным");
        }
        this.permits = permits;
    }

    public void acquire(int count) {
        if (count <= 0) {
            throw new IllegalArgumentException("Количество разрешений должно быть положительным");
        }

        Thread current = Thread.currentThread();

        synchronized (this) {
            waiting.add(current);
        }

        boolean interrupted = false;

        while (true) {
            synchronized (this) {
                if (waiting.peek() == current && permits >= count) {
                    permits -= count;
                    waiting.remove();
                    wakeFirst();
                    break;
                }
            }

            if (Thread.interrupted()) {
                interrupted = true;
            }

            LockSupport.park(this);
        }

        if (interrupted) {
            current.interrupt();
        }
    }

    public void release(int count) {
        if (count <= 0) {
            throw new IllegalArgumentException("Количество разрешений должно быть положительным");
        }

        synchronized (this) {
            permits += count;
            wakeFirst();
        }
    }

    private void wakeFirst() {
        Thread first = waiting.peek();

        if (first != null) {
            LockSupport.unpark(first);
        }
    }

    public static void main(String[] args) {
        Semaphore semaphore = new Semaphore(2);

        for (int i = 1; i <= 4; i++) {
            Thread thread = new Thread(() -> {
                semaphore.acquire(1);

                try {
                    System.out.println(Thread.currentThread().getName() + " вошёл");
                    Thread.sleep(500);
                    System.out.println(Thread.currentThread().getName() + " вышел");
                } catch (InterruptedException e) {
                    Thread.currentThread().interrupt();
                } finally {
                    semaphore.release(1);
                }
            }, "Поток-" + i);

            thread.start();
        }
    }
}
