package hire

import java.time.LocalDate

private const val COUNTER = "North workshop"

private object CounterPrinter : PrintQueue {
    private var sequence = 0

    override suspend fun send(text: String) {
        println("$COUNTER · ${++sequence}")
        println(text)
        println()
    }
}

suspend fun main() {
    val inventory = Inventory.create {
        +Drill(AssetTag.parse("DR-104"), volts = 18)
        +Drill(AssetTag.parse("DR-109"), volts = 24, dailyRate = Money(1_650))
        +Ladder(AssetTag.parse("LD-302"), sections = 3)
        toolkit("TK-042", "Bicycle repair kit")
        toolkit("TK-046", "Ébéniste · coffret de gravure", Money(750))
    }

    val saturday = LocalDate.of(2027, 5, 1)
    val weekend = Period(saturday, saturday.plusDays(2))
    val ladder = requireNotNull(inventory["LD-302"])
    val drill = inventory.ofType<Drill>().first()
    val toolkit = requireNotNull(inventory["TK-042"])
    val closures = maintenance {
        block(ladder, saturday, "Annual safety inspection")
        block(drill, Period(saturday.plusDays(10), saturday.plusDays(12)), "Battery replacement")
    }

    val desk = HireDesk(inventory, closures, Tariff.Weekly)
    val member = Member("M-024", "María Sol", setOf(Licence.POWER, Licence.HEIGHT))
    val trainee = Member("M-081", "Amir Khan")
    val receipt = Receipt()

    fun availableTo(member: Member): List<AssetTag> =
        inventory.find(member) { item ->
            desk.availability(member, item.tag, weekend) == Availability.Available
        }.map { it.tag }.toList()

    println("Available to ${trainee.name} · ${availableTo(trainee)}")
    println("Available to ${member.name} · ${availableTo(member)}")

    val first = desk.reserve(member, drill.tag, weekend)
    val second = desk.reserve(trainee, toolkit.tag, weekend)
    desk.extend(first.number, days = 5)
    desk.collect(first.number, saturday, "Léa")
    desk.collect(second.number, saturday, "Léa")
    receipt.printBatch(desk.ledger.active(), CounterPrinter)

    val tuesday = saturday.plusDays(3)
    val overdue = desk.ledger.overdue(tuesday)
    CounterPrinter.send(Reminder(tuesday)(overdue))
    desk.receive(second.number, tuesday, Condition.Damaged("Broken chain splitter"))
    println(desk.release(toolkit.tag))
    desk.receive(first.number, saturday.plusDays(7))

    val next = desk.reserve(member, ladder.tag, Period(tuesday, tuesday.plusDays(1)))
    desk.cancel(next.number, "Installation moved indoors")
    val finalRecords = listOf(first, second, next).map { requireNotNull(desk[it.number]) }
    receipt.printBatch(finalRecords, CounterPrinter)
    println("Drill history · ${desk.ledger.history(first.number).map { it.stage }}")
}
