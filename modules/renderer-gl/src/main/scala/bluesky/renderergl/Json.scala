package bluesky.renderergl

/** Minimal immutable JSON value: just enough to read the header of a glTF file. Wrong shapes throw. */
private[renderergl] enum Json(val tag: Int):
  case Obj(fields: Map[String, Json]) extends Json(Json.ObjTag)
  case Arr(items: Vector[Json]) extends Json(Json.ArrTag)
  case Str(text: String) extends Json(Json.StrTag)
  case Num(number: Double) extends Json(Json.NumTag)
  case Bool(flag: Boolean) extends Json(Json.BoolTag)
  case Null extends Json(Json.NullTag)

  def get(key: String): Option[Json] =
    this match
      case Obj(fields) => fields.get(key)
      case _           => None
  end get

  def apply(key: String): Json =
    get(key).getOrElse(throw IllegalStateException(s"Missing JSON field '$key'"))
  end apply

  def asVector: Vector[Json] =
    this match
      case Arr(items) => items
      case _          => throw IllegalStateException("Expected a JSON array")
  end asVector

  def asDouble: Double =
    this match
      case Num(number) => number
      case _           => throw IllegalStateException("Expected a JSON number")
  end asDouble

  def asInt: Int = asDouble.toInt

  def asString: String =
    this match
      case Str(text) => text
      case _         => throw IllegalStateException("Expected a JSON string")
  end asString
end Json

private[renderergl] object Json:
  inline val ObjTag = 0
  inline val ArrTag = 1
  inline val StrTag = 2
  inline val NumTag = 3
  inline val BoolTag = 4
  inline val NullTag = 5

  private inline val HexRadix = 16
  private inline val UnicodeDigits = 4

  def parse(source: String): Json =
    val parser: Parser = new Parser(source)
    parser.document()
  end parse

  /** Recursive-descent parser over `source`; its position is local to one `parse` call. */
  private final class Parser(source: String):
    private var pos: Int = 0

    def document(): Json =
      val result: Json = value()
      skipBlanks()
      if pos != source.length then fail("trailing content")
      result
    end document

    private def fail(what: String): Nothing =
      throw IllegalStateException(s"Invalid JSON at offset $pos: $what")
    end fail

    private def skipBlanks(): Unit =
      while pos < source.length && source.charAt(pos) <= ' ' do pos += 1
    end skipBlanks

    private def peek(): Char =
      skipBlanks()
      if pos >= source.length then fail("unexpected end")
      source.charAt(pos)
    end peek

    private def expect(c: Char): Unit =
      if peek() != c then fail(s"expected '$c'")
      pos += 1
    end expect

    private def literal(word: String, result: Json): Json =
      if !source.startsWith(word, pos) then fail(s"expected $word")
      pos += word.length
      result
    end literal

    private def value(): Json =
      peek() match
        case '{' => Obj(sequence('{', '}')(field()).toMap)
        case '[' => Arr(sequence('[', ']')(value()))
        case '"' => Str(string())
        case 't' => literal("true", Bool(true))
        case 'f' => literal("false", Bool(false))
        case 'n' => literal("null", Null)
        case _   => number()
    end value

    private def field(): (String, Json) =
      if peek() != '"' then fail("expected a field name")
      val key: String = string()
      expect(':')
      key -> value()
    end field

    private def sequence[A](open: Char, close: Char)(element: => A): Vector[A] =
      expect(open)
      val out = Vector.newBuilder[A]
      if peek() != close then
        out += element
        while peek() == ',' do
          pos += 1
          out += element
      expect(close)
      out.result()
    end sequence

    private def string(): String =
      pos += 1
      val out: StringBuilder = new StringBuilder()
      while pos < source.length && source.charAt(pos) != '"' do
        val c: Char = source.charAt(pos)
        pos += 1
        if c == '\\' then out.append(escaped()) else out.append(c)
      if pos >= source.length then fail("unterminated string")
      pos += 1
      out.toString
    end string

    private def escaped(): Char =
      if pos >= source.length then fail("unterminated escape")
      val c: Char = source.charAt(pos)
      pos += 1
      c match
        case 'n' => '\n'
        case 't' => '\t'
        case 'r' => '\r'
        case 'b' => '\b'
        case 'f' => '\f'
        case 'u' =>
          if pos + UnicodeDigits > source.length then fail("short unicode escape")
          val code: Int = Integer.parseInt(source.substring(pos, pos + UnicodeDigits), HexRadix)
          pos += UnicodeDigits
          code.toChar
        case other => other
    end escaped

    private def number(): Json =
      val start: Int = pos
      while pos < source.length && "+-.eE0123456789".indexOf(source.charAt(pos).toInt) >= 0 do pos += 1
      source.substring(start, pos).nn.toDoubleOption.fold(fail("expected a value"))(Num(_))
    end number

  end Parser

end Json
