package wayland4s.examples

import org.lwjgl.opengles.GLES20.*

private object Renderer {
  private val vertexShader = """
    attribute vec2 position;
    attribute vec3 color;
    varying lowp vec3 vertexColor;

    void main() {
      gl_Position = vec4(position, 0.0, 1.0);
      vertexColor = color;
    }
  """

  private val fragmentShader = """
    varying lowp vec3 vertexColor;

    void main() {
      gl_FragColor = vec4(vertexColor, 1.0);
    }
  """

  // The program and vertex buffers live for the lifetime of our unshared context.
  def init(): Unit = {
    val program = glCreateProgram()

    def attach(kind: Int, source: String): Unit = {
      val shader = glCreateShader(kind)
      glShaderSource(shader, source)
      glCompileShader(shader)
      if (glGetShaderi(shader, GL_COMPILE_STATUS) == GL_FALSE)
        sys.error(glGetShaderInfoLog(shader))
      glAttachShader(program, shader)
      glDeleteShader(shader)
    }

    attach(GL_VERTEX_SHADER, vertexShader)
    attach(GL_FRAGMENT_SHADER, fragmentShader)
    glLinkProgram(program)
    if (glGetProgrami(program, GL_LINK_STATUS) == GL_FALSE)
      sys.error(glGetProgramInfoLog(program))
    glUseProgram(program)

    def attribute(name: String, size: Int, values: Float*): Unit = {
      val index = glGetAttribLocation(program, name)
      glBindBuffer(GL_ARRAY_BUFFER, glGenBuffers())
      glBufferData(GL_ARRAY_BUFFER, values.toArray, GL_STATIC_DRAW)
      glEnableVertexAttribArray(index)
      glVertexAttribPointer(index, size, GL_FLOAT, false, 0, 0L)
    }

    attribute("position", 2, 0f, 0.75f, -0.75f, -0.75f, 0.75f, -0.75f)
    attribute("color", 3, 1f, 0f, 0f, 0f, 1f, 0f, 0f, 0f, 1f)
    glClearColor(0f, 0f, 0f, 1f)
  }

  def draw(width: Int, height: Int): Unit = {
    glViewport(0, 0, width, height)
    glClear(GL_COLOR_BUFFER_BIT)
    glDrawArrays(GL_TRIANGLES, 0, 3)
    val error = glGetError()
    if (error != GL_NO_ERROR) sys.error(f"OpenGL ES error 0x$error%04x")
  }
}
