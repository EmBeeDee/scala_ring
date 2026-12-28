package net.snowtiger.ringing

import org.junit.Assert._
import org.junit.Test

class MethodTest
{
	@Test def equalMethodsHaveEqualHashCodes(): Unit =
	{
		val cambridge = new Method(8, "-38-14-1258-36-14-58-16-78", "12")
		val named = NamedMethod("Cambridge", 8, "-38-14-1258-36-14-58-16-78", "12")
		assertEquals(cambridge, named)
		assertEquals(cambridge.hashCode, named.hashCode)
	}
}
