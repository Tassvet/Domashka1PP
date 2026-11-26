package PPdoma8;

public class Barrier {
    private final int threadCount;
    private int arrivedThreads = 0;
    private int round = 0;

    public Barrier(int threadCount) {
        if (threadCount <= 0) {
            throw new IllegalArgumentException("Количество потоков должно быть положительным");
        }

        this.threadCount = threadCount;
    }

    public synchronized void await() throws InterruptedException {
        int myRound = round;
        arrivedThreads++;

        if (arrivedThreads == threadCount) {
            arrivedThreads = 0;
            round++;
            notifyAll();
        } else {
            while (myRound == round) {
                wait();
            }
        }
    }

    public static void main(String[] args) {
        Barrier barrier = new Barrier(3);

        for (int i = 1; i <= 3; i++) {
            Thread thread = new Thread(() -> {
                String name = Thread.currentThread().getName();

                System.out.println(name + " пришёл к барьеру");

                try {
                    barrier.await();
                    System.out.println(name + " прошёл барьер");
                } catch (InterruptedException e) {
                    Thread.currentThread().interrupt();
                    System.out.println(name + " был прерван");
                }
            }, "Поток-" + i);

            thread.start();
        }
    }
}