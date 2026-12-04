package gov.nih.nci.doe.web;

import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.boot.web.servlet.FilterRegistrationBean;
import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.ComponentScan;
import org.springframework.context.annotation.Configuration;
import org.springframework.security.config.annotation.method.configuration.EnableMethodSecurity;
import org.springframework.security.config.annotation.web.builders.HttpSecurity;
import org.springframework.security.config.annotation.web.configuration.EnableWebSecurity;
import org.springframework.security.config.annotation.web.configuration.WebSecurityCustomizer;
import org.springframework.security.crypto.password.Pbkdf2PasswordEncoder;
import org.springframework.security.web.SecurityFilterChain;

@Configuration
@EnableWebSecurity
@EnableMethodSecurity(prePostEnabled = true)
@ComponentScan("gov.nih.nci.doe.web")
public class SecurityConfig {

	@Autowired
	private AuthenticationProvider authProvider;

	@Autowired
	private LoginAuthenticationSuccessHandler successHandler;

	@Bean
	public SecurityFilterChain filterChain(HttpSecurity http) throws Exception {

		http.authenticationProvider(authProvider);

		// Spring Security 5 permitted any request not matched by a rule; Spring Security 6
		// denies unmatched requests by default, so permit them explicitly to keep the
		// pre-upgrade behavior (only /performInferencing/** requires authentication).
		http.authorizeHttpRequests(auth -> auth.requestMatchers("/performInferencing/**").authenticated()
				.anyRequest().permitAll())
				.formLogin(form -> form.failureUrl("/loginTab?error").successHandler(successHandler)
						.loginPage("/login").permitAll())
				.csrf(csrf -> csrf.disable());

		return http.build();
	}

	@Bean
	public WebSecurityCustomizer webSecurityCustomizer() {
		return web -> web.ignoring().requestMatchers("/images/**", "/css/**", "/js/**", "/prototype/**");
	}

	@Bean
	public Pbkdf2PasswordEncoder passwordEncoder() {
		// Matches the legacy new Pbkdf2PasswordEncoder() (HmacSHA1, 185000 iterations,
		// 16-byte salt, empty secret) so previously stored password hashes still verify.
		return Pbkdf2PasswordEncoder.defaultsForSpringSecurity_v5_5();
	}

	@SuppressWarnings({ "rawtypes", "unchecked" })
	@Bean
	public FilterRegistrationBean xssPreventFilter() {
		FilterRegistrationBean registrationBean = new FilterRegistrationBean();

		registrationBean.setFilter(new XSSFilter());
		registrationBean.addUrlPatterns("/*");

		return registrationBean;
	}
}
